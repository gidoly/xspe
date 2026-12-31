;;;; bsd.lisp - bsd:u, bsd:a and bsd:s: Horizon's BSD sockets, on the network state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/network/bsd.c, its tables in
;;;; abi/ and the checks of src/common/network/net.c ([SCARLETNX]), which are
;;;; ported from Eden (src/core/hle/service/sockets/bsd.cpp,
;;;; src/core/internal_network/network.cpp, branch lizzie/refactor-networking-12):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project, GPL-3.0-or-later
;;;; SPDX-FileCopyrightText: Copyright 2018 yuzu Emulator Project (GPL-2.0-or-later)
;;;;
;;;; The interface is declared here (DEFIPC-COMMAND), as
;;;; ScarletNX's bsd.swipc first declared it (src/os/horizon/ipc/ifaces.lisp). A socket command answers with
;;;; success, and its result (a count or -1) and errno (Linux's numbering,
;;;; which Horizon's bsd reports) in the reply. A command that the interface
;;;; does not declare answers -1 and EOPNOTSUPP (bsd_unknown).
;;;;
;;;; The sockets are the network state's (src/lib/net.lisp): on the run's
;;;; backend (--net, loop by default: the console's loopback alone, as
;;;; ScarletNX with its network option off). This file keeps the guest's
;;;; rules: each session's descriptors (0 to 127, the lowest free one first)
;;;; and the state's socket each one names, FreeBSD's sockaddrs, option
;;;; numbers, poll bits and MSG flags, and the waits.
;;;;
;;;;   * RegisterClient, RegisterClientShared, RegisterClientOunce: errno 0.
;;;;     The transfer memory is the console's buffer space: none is needed.
;;;;   * Socket and SocketExempt: IPv4 (2) and IPv6 (28), else EAFNOSUPPORT.
;;;;     bsd:u refuses raw and seqpacket sockets with EINVAL, except raw
;;;;     ICMP (Eden). SOCK_NONBLOCK and SOCK_CLOEXEC come off the type.
;;;;   * A sockaddr: 8 bytes at least (family 0 is AF_INET, as FreeBSD's bind
;;;;     reads old code), 24 for AF_INET6; the port and the addresses in the
;;;;     network's order, an IPv6 scope in the console's. One written back is
;;;;     cut to the buffer, and its length written (a BSD stack's answer).
;;;;   * SetSockOpt and GetSockOpt: Horizon's levels and options
;;;;     (abi/bsd_sockopt.inc) as the state's. An option Horizon does not
;;;;     have is accepted and not set (said once), and a get of it is
;;;;     ENOPROTOOPT; one Horizon ignores is accepted, and reads as 0. The
;;;;     timeouts are timevals of 16 bytes (the state's checks: EINVAL, EDOM).
;;;;     Another option shorter than its value: EINVAL.
;;;;   * Fcntl: F_GETFL and F_SETFL (O_NONBLOCK, as the SDK sends it, 0x800,
;;;;     or FreeBSD's 0x4), F_GETFD and F_SETFD; another EINVAL. Ioctl:
;;;;     FIONBIO and FIONREAD, another EINVAL (said once), as ScarletNX.
;;;;   * Accept: the new socket takes the listener's O_NONBLOCK (FreeBSD's,
;;;;     as ScarletNX's comment says).
;;;;   * A call that would block (EAGAIN) on a blocking socket, and not with
;;;;     MSG_DONTWAIT (0x80), waits: the request parks in the kernel
;;;;     (request-park) on bsd's word, for SO_RCVTIMEO (Recv, RecvFrom, Read,
;;;;     Accept) or SO_SNDTIMEO (Send, SendTo, Write) when one is set. Each
;;;;     bsd command that moves the state's changes (*NET-CHANGES*) lets the
;;;;     other parked requests come again, and each tries once more. A
;;;;     request whose time ran out answers EAGAIN.
;;;;   * Poll and Select: the state's poll set (FreeBSD's bits mapped, a
;;;;     descriptor not open NVAL in Poll, EBADF in Select), as ScarletNX
;;;;     answers them. With nothing ready and a timeout that is not 0, the
;;;;     request parks as above for the timeout; when its time ran out, the
;;;;     count of what is ready then (0). Poll of no entries is -1 with errno
;;;;     0 (Eden).
;;;;   * Close closes the state's socket when no other descriptor names it.
;;;;     DuplicateSocket (bsd:s only, Eden; else EINVAL) gives a second
;;;;     descriptor of the same socket.
;;;;
;;;;   * EventFd: in-memory Linux-semantics counter/semaphore descriptor
;;;;     (EFD_SEMAPHORE, EFD_NONBLOCK, EFD_CLOEXEC), usable with Read,
;;;;     Write, Poll, Select, Fcntl, Ioctl (FIONBIO/FIONREAD), and Close.
;;;;
;;;; Not ported: Sysctl (EOPNOTSUPP); Open (no devices: ENOENT); MSG_OOB
;;;; and MSG_WAITALL (a recv answers with what came; MSG_WAITALL said once);
;;;; Eden's rooms and the broadcast companions of ScarletNX.

(in-package :os.horizon.service)

;; errno, Linux's numbering (ScarletNX's src/common/network/abi/errno.inc), as the state's
(defconstant bsd-enoent 2)
(defconstant bsd-ebadf 9)
(defconstant bsd-eagain 11)
(defconstant bsd-enobufs 105)
(defconstant bsd-efault 14)
(defconstant bsd-einval 22)
(defconstant bsd-emfile 24)
(defconstant bsd-esocktnosupport 94)
(defconstant bsd-eopnotsupp 95)
(defconstant bsd-eafnosupport 97)
(defconstant bsd-enoprotoopt 92)

(defconstant bsd-af-inet 2)
(defconstant bsd-af-inet6 28)
(defconstant bsd-sock-stream 1)
(defconstant bsd-sock-dgram 2)
(defconstant bsd-sock-raw 3)
(defconstant bsd-sock-seqpacket 5)
(defconstant bsd-sock-flags #x30000000)            ; SOCK_NONBLOCK | SOCK_CLOEXEC
(defconstant bsd-o-nonblock-nx #x800)              ; what the SDK and libnx send (Eden's NONBLOCK_NX)
(defconstant bsd-o-nonblock #x4)                   ; FreeBSD's
(defconstant bsd-efd-semaphore #x1)                ; EventFd flags (ScarletNX's BSD_EFD_*)
(defconstant bsd-efd-cloexec-nx #x2)               ; nn::socket::EventFdFlag::CloseOnExec
(defconstant bsd-efd-nonblock #x4)
(defconstant bsd-efd-cloexec #x80000)
(defconstant bsd-efd-cloexec-bsd #x100000)         ; FreeBSD's O_CLOEXEC
(defconstant bsd-efd-flags (logior bsd-efd-semaphore bsd-efd-cloexec-nx bsd-efd-nonblock
                                   bsd-o-nonblock-nx bsd-efd-cloexec bsd-efd-cloexec-bsd))
(defconstant bsd-sol-socket #xFFFF)
(defconstant bsd-msg-peek #x2)                     ; abi/bsd_msgflag.inc
(defconstant bsd-msg-waitall #x40)
(defconstant bsd-msg-dontwait #x80)
(defconstant bsd-fionbio #x8004667E)
(defconstant bsd-fionread #x4004667F)
(defconstant bsd-name-bsd-s #x733A647362)          ; "bsd:s", as sm reads it
(defconstant bsd-max-fd 128)                       ; a session's descriptors (ScarletNX's BSD_MAX_FD)
(defconstant bsd-slots 256)                        ; the descriptors of all sessions
(defconstant bsd-chunk #x10000)                    ; the most bytes a call moves through the staging area
(defconstant bsd-park-tag 3)                       ; the top byte of a parked call's word (nvdrv's 1, vi's 2)
(defconstant bsd-park-word (ash bsd-park-tag 56))
;; an option's answer of BSD-OPTION that is not the state's level and name
(defconstant bsd-opt-none #xFFFFFFFF)              ; Horizon has no such option
(defconstant bsd-opt-ignored #xFFFFFFFE)           ; Horizon takes it and does nothing

;; a descriptor's slot: its session's object + 1 (0: free), its number, the state's socket it names
(declaim (type (simple-array (unsigned-byte 32) (256)) *bsd-owner* *bsd-fd* *bsd-sock*)
         (type (unsigned-byte 32) *bsd-changes* *bsd-said*)
         (type (unsigned-byte 64) *bsd-parked* *bsd-late* *bsd-monitor-pid*))
(defparameter *bsd-owner* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *bsd-fd* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *bsd-sock* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *bsd-changes* 0)         ; the state's changes when bsd last let its parked calls come again
(defparameter *bsd-said* 0)
(defparameter *bsd-parked* 0)          ; the calls that parked
(defparameter *bsd-late* 0)            ; the parked calls whose time ran out
(defparameter *bsd-monitor-pid* 0)

(defun bsd-say-once (bit)
  (declare (type (unsigned-byte 32) bit))
  (if (logbitp bit *bsd-said*) nil (progn (setq *bsd-said* (logior *bsd-said* (ash 1 bit))) t)))

;; bsd's part of SERVICES-RESET (hooks.lisp): the state's sockets closed, loopnet's rings let go
(defun bsd-reset ()
  (dotimes (i bsd-slots) (setf (aref *bsd-owner* i) 0))
  (net-reset)
  (loopnet-reset)
  (setq *bsd-changes* 0 *bsd-said* 0 *bsd-parked* 0 *bsd-late* 0 *bsd-monitor-pid* 0)
  nil)

(defun bsd-release (s)
  "slot S let go; its socket closed when no other slot names it"
  (declare (type (unsigned-byte 32) s))
  (setf (aref *bsd-owner* s) 0)
  (let ((shared nil))
    (dotimes (i bsd-slots)
      (when (and (/= (aref *bsd-owner* i) 0) (= (aref *bsd-sock* i) (aref *bsd-sock* s))) (setq shared t)))
    (unless shared (net-close (aref *bsd-sock* s))))
  nil)

;; bsd's part of OBJ-FREED (hooks.lisp): a session's descriptors close with it
(defun bsd-obj-freed (o)
  (declare (type (unsigned-byte 32) o))
  (dotimes (i bsd-slots)
    (when (= (aref *bsd-owner* i) (+ o 1)) (bsd-release i)))
  (bsd-wake)
  nil)

;;; ---- the descriptors ------------------------------------------------------------------------------

(defun bsd-slot (self fd)
  "the slot of the descriptor FD of session SELF -> its index, or BSD-SLOTS"
  (declare (type (unsigned-byte 32) self) (type (signed-byte 32) fd))
  (if (or (< fd 0) (>= fd bsd-max-fd))
      bsd-slots
      (dotimes (i bsd-slots bsd-slots)
        (when (and (= (aref *bsd-owner* i) (+ self 1)) (= (aref *bsd-fd* i) fd)) (return i)))))

(defun bsd-find-socket (fd)
  "the network state's socket id of open bsd descriptor FD, or +net-fail+ when no open session holds FD"
  (declare (type (signed-byte 32) fd))
  (if (or (< fd 0) (>= fd bsd-max-fd))
      +net-fail+
      (dotimes (i bsd-slots +net-fail+)
        (when (and (/= (aref *bsd-owner* i) 0) (= (aref *bsd-fd* i) fd))
          (return (aref *bsd-sock* i))))))

(defun bsd-free-fd (self)
  "the lowest descriptor that session SELF does not use -> it, or BSD-MAX-FD"
  (declare (type (unsigned-byte 32) self))
  (dotimes (fd bsd-max-fd bsd-max-fd)
    (when (= (bsd-slot self fd) bsd-slots) (return fd))))

(defun bsd-new (self id)
  "the state's socket ID in a new descriptor of session SELF -> the descriptor, or -EMFILE (ID closed when no
   other descriptor names it)"
  (declare (type (unsigned-byte 32) self id))
  (let ((fd (bsd-free-fd self)) (s bsd-slots))
    (declare (type (unsigned-byte 32) fd s))
    (dotimes (i bsd-slots)
      (when (and (= s bsd-slots) (= (aref *bsd-owner* i) 0)) (setq s i)))
    (if (or (= fd bsd-max-fd) (= s bsd-slots))
        (let ((shared nil))
          (dotimes (i bsd-slots) (when (and (/= (aref *bsd-owner* i) 0) (= (aref *bsd-sock* i) id)) (setq shared t)))
          (unless shared (net-close id))
          (ipc-say 1 "bsd: no free descriptor")
          (- bsd-emfile))
        (progn (setf (aref *bsd-owner* s) (+ self 1) (aref *bsd-fd* s) fd (aref *bsd-sock* s) id)
               fd))))

(defun bsd-net (v)
  "the state's answer V as bsd's: the count, or -errno"
  (declare (type (unsigned-byte 32) v))
  (if (= v +net-fail+) (- *net-error*) (min v #x7FFFFFFF)))

(defun bsd-wake ()
  "when the state changed since the last time: the parked calls of the other threads come again"
  (unless (= *net-changes* *bsd-changes*)
    (setq *bsd-changes* *net-changes*)
    (do-parked-requests (slot w)
      (when (and (= w bsd-park-word) (/= slot *thr-current*)) (request-resume slot))))
  nil)

;; a socket command's answer: R (a count, or -errno) into RET and BSD-ERRNO -> success; the parked calls woken
;; when the state changed
(defmacro bsd-reply (r ret err)
  (let ((v (gensym "R")))
    `(let ((,v ,r))
       (declare (type (signed-byte 32) ,v))
       (setq ,ret (if (< ,v 0) -1 ,v) ,err (if (< ,v 0) (- ,v) 0))
       (bsd-wake)
       rc-ok)))

;; the same with a length: LEN into OUT-LEN with success, 0 with an error
(defmacro bsd-reply-len (r len ret err out-len)
  (let ((v (gensym "R")))
    `(let ((,v ,r))
       (declare (type (signed-byte 32) ,v))
       (setq ,out-len (if (< ,v 0) 0 ,len))
       (bsd-reply ,v ,ret ,err))))

(defun bsd-tick (changed)
  "after the services' tick polled the host's sockets (NET-TICK, on --net lan and host): when one's events
   changed (CHANGED), each parked call comes again"
  (when changed
    (setq *bsd-changes* *net-changes*)
    (do-parked-requests (slot w)
      (when (= w bsd-park-word) (request-resume slot))))
  nil)

(defun bsd-wait (r id dontwait timeout)
  "R, a call's answer on socket ID: when it would block (-EAGAIN) a blocking socket, and DONTWAIT is not set,
   the request parks for TIMEOUT microseconds (0: no deadline) and comes again; once its time ran out, R"
  (declare (type (signed-byte 32) r) (type (unsigned-byte 32) id) (type (unsigned-byte 64) timeout)
           (type boolean dontwait))
  (cond ((or (/= r (- bsd-eagain)) (= (net-nonblock id) 1) dontwait) r)
        ((request-late-p) (setq *bsd-late* (+ *bsd-late* 1)) r)
        (t (setq *bsd-parked* (+ *bsd-parked* 1))
           (request-park bsd-park-word timeout)
           r)))

;;; ---- addresses ------------------------------------------------------------------------------------

(defun bsd-be (a n)
  "the N bytes at A as a number in the network's order"
  (declare (type (unsigned-byte 64) a) (type (unsigned-byte 32) n))
  (let ((v 0))
    (declare (type (unsigned-byte 64) v))
    (dotimes (i n) (setq v (logior (ash v 8) (wr8 (+ a i)))))
    v))

(defun bsd-put-be (a n v)
  "V as N bytes at A, in the network's order"
  (declare (type (unsigned-byte 64) a v) (type (unsigned-byte 32) n))
  (dotimes (i n) (ww8 (+ a i) (ldb (byte 8 (* 8 (- n 1 i))) v)))
  nil)

(defun bsd-addr-in (a n)
  "the guest's sockaddr at A of N bytes as the state's call's address -> 0, or -errno"
  (declare (type (unsigned-byte 64) a n))
  (net-addr-none)
  (if (or (= a 0) (< n 8))
      (- bsd-einval)
      (let ((fam (wr8 (+ a 1))) (port (bsd-be (+ a 2) 2)))
        (declare (type (unsigned-byte 32) fam port))
        (cond ((or (= fam 0) (= fam bsd-af-inet)) (net-addr-v4 (bsd-be (+ a 4) 4) port) 0)
              ((and (= fam bsd-af-inet6) (>= n 24))
               (net-addr-v6 (bsd-be (+ a 8) 8) (bsd-be (+ a 16) 8) port (bsd-be (+ a 4) 4)
                            (if (>= n 28) (wr32 (+ a 24)) 0))
               0)
              (t (- bsd-eafnosupport))))))

(defun bsd-addr-out (dst cap)
  "the state's call's address as the guest's sockaddr, what fits of it into DST of CAP bytes -> the length
   written"
  (declare (type (unsigned-byte 64) dst cap))
  (let* ((v6 (= *net-family* +net-inet6+)) (full (if v6 28 16)) (n (if (= dst 0) 0 (min full cap))))
    (declare (type (unsigned-byte 64) full n))
    (when (> n 0)
      (let* ((top *stage-top*) (b (stage-alloc 28)))
        (declare (type (unsigned-byte 32) top b))
        (dotimes (i 28) (mem-write 8 (+ b i) 0))
        (mem-write 8 b full)
        (mem-write 8 (+ b 1) (if v6 bsd-af-inet6 bsd-af-inet))
        (mem-write 8 (+ b 2) (ldb (byte 8 8) *net-port*))
        (mem-write 8 (+ b 3) (ldb (byte 8 0) *net-port*))
        (if v6
            (progn (dotimes (i 4) (mem-write 8 (+ b 4 i) (ldb (byte 8 (* 8 (- 3 i))) *net-flow*)))
                   (dotimes (i 8) (mem-write 8 (+ b 8 i) (ldb (byte 8 (* 8 (- 7 i))) *net-a6-hi*)))
                   (dotimes (i 8) (mem-write 8 (+ b 16 i) (ldb (byte 8 (* 8 (- 7 i))) *net-a6-lo*)))
                   (dotimes (i 4) (mem-write 8 (+ b 24 i) (ldb (byte 8 (* 8 i)) *net-scope*))))
            (dotimes (i 4) (mem-write 8 (+ b 4 i) (ldb (byte 8 (* 8 (- 3 i))) *net-a4*))))
        (dotimes (i n) (ww8 (+ dst i) (mem-read 8 (+ b i))))
        (setq *stage-top* top)))
    n))

;;; ---- the bytes: the guest's buffers are in the wide space, the state's in the staging area ---------

(defun bsd-to-flat (flat a n)
  "N bytes of the guest at A to the staging area at FLAT"
  (declare (type (unsigned-byte 32) flat n) (type (unsigned-byte 64) a))
  (let ((i 0))
    (declare (type (unsigned-byte 32) i))
    (loop while (<= (+ i 8) n) do (mem-write 64 (+ flat i) (wr64 (+ a i)) :le) (setq i (+ i 8)))
    (loop while (< i n) do (mem-write 8 (+ flat i) (wr8 (+ a i))) (setq i (+ i 1))))
  nil)

(defun bsd-from-flat (a flat n)
  "N bytes of the staging area at FLAT to the guest at A"
  (declare (type (unsigned-byte 32) flat n) (type (unsigned-byte 64) a))
  (let ((i 0))
    (declare (type (unsigned-byte 32) i))
    (loop while (<= (+ i 8) n) do (ww64 (+ a i) (mem-read 64 (+ flat i) :le)) (setq i (+ i 8)))
    (loop while (< i n) do (ww8 (+ a i) (mem-read 8 (+ flat i))) (setq i (+ i 1))))
  nil)

(declaim (type (unsigned-byte 64) *bsd-addr-len*))
(defparameter *bsd-addr-len* 0)        ; the length of the address a RecvFrom or an Accept wrote

(defun bsd-send (s msg size flags a n)
  "Send (A 0), SendTo or Write of the SIZE bytes at MSG on slot S -> the count, or -errno; a send that would
   block a blocking socket waits (SO_SNDTIMEO)"
  (declare (type (unsigned-byte 32) s flags) (type (unsigned-byte 64) msg size a n))
  (if (and (= msg 0) (> size 0))
      (- bsd-efault)
      (let ((id (aref *bsd-sock* s)) (r (if (= a 0) 0 (bsd-addr-in a n))))
        (declare (type (unsigned-byte 32) id) (type (signed-byte 32) r))
        (when (= r 0)
          (let* ((top *stage-top*) (m (wrap 32 (min size bsd-chunk))) (flat (stage-alloc bsd-chunk)))
            (declare (type (unsigned-byte 32) top m flat))
            (if (= flat 0)
                (setq r (- bsd-enobufs))
                (progn
                  (bsd-to-flat flat msg m)
                  ;; a datagram longer than the chunk keeps its size: the state refuses it (EMSGSIZE, past 65507
                  ;; bytes) before a byte moves
                  (setq r (bsd-net (net-send id flat (if (= (net-type id) +net-stream+) m (wrap 32 (min size #xFFFFFFFF)))
                                             0 (if (= a 0) 0 1))))))
            (setq *stage-top* top)))
        (bsd-wait r id (logbitp 7 flags) (net-sndtimeo id)))))

(defun bsd-recv (s msg size flags a cap)
  "Recv, RecvFrom (the sender to A of CAP bytes, A 0: none) or Read into the SIZE bytes at MSG on slot S -> the
   count, or -errno; one that would block a blocking socket waits (SO_RCVTIMEO). *BSD-ADDR-LEN* the sender's
   length"
  (declare (type (unsigned-byte 32) s flags) (type (unsigned-byte 64) msg size a cap))
  (setq *bsd-addr-len* 0)
  (if (and (= msg 0) (> size 0))
      (- bsd-efault)
      (progn
        (when (and (logbitp 6 flags) (bsd-say-once 0))
          (ipc-say 1 "bsd: MSG_WAITALL: a recv answers with what came"))
        (let* ((id (aref *bsd-sock* s)) (top *stage-top*) (m (wrap 32 (min size bsd-chunk))) (flat (stage-alloc bsd-chunk))
               (v (if (= flat 0) +net-fail+ (net-recv id flat m (if (logbitp 1 flags) +net-msg-peek+ 0))))
               (r (if (= flat 0) (- bsd-enobufs) (bsd-net v))))
          (declare (type (unsigned-byte 32) id top m flat v) (type (signed-byte 32) r))
          (when (>= r 0)
            (bsd-from-flat msg flat (wrap 32 r))
            (unless (or (= a 0) (= (net-type id) +net-stream+) (net-eventfd-p id))
              (setq *bsd-addr-len* (bsd-addr-out a cap))))
          (setq *stage-top* top)
          (bsd-wait r id (logbitp 7 flags) (net-rcvtimeo id))))))

;;; ---- the options ----------------------------------------------------------------------------------

;; (bsd-opt-table (level slevel) (name sname)... ...): Horizon's levels and options (ScarletNX's
;; abi/bsd_sockopt.inc) to the state's (Linux's), :ignored for one it takes and does nothing with
(defmacro bsd-opt-table (&rest levels)
  `(cond
     ,@(mapcar (lambda (l)
                 `((= level ,(first (first l)))
                   (cond ,@(mapcar (lambda (o)
                                     `((= name ,(first o))
                                       ,(if (eq (second o) :ignored)
                                            'bsd-opt-ignored
                                            (logior (ash (second (first l)) 16) (second o)))))
                                   (rest l))
                         (t bsd-opt-none))))
               levels)
     (t bsd-opt-none)))

(defun bsd-option (level name)
  "Horizon's option NAME of LEVEL as the state's: its level (high half) and name, BSD-OPT-IGNORED or
   BSD-OPT-NONE"
  (declare (type (unsigned-byte 32) level name))
  (bsd-opt-table
   ((#xFFFF 1) (#x1 1) (#x2 30) (#x4 2) (#x8 9) (#x10 5) (#x20 6) (#x80 13) (#x100 10) (#x200 15) (#x800 #x7F00)
    (#x1001 7) (#x1002 8) (#x1003 19) (#x1004 18) (#x1005 21) (#x1006 20) (#x1007 4) (#x1008 3) (#x1016 38)
    (#x40 :ignored) (#x400 :ignored) (#x1000 :ignored) (#x4000 :ignored) (#x8000 :ignored) (#x10000 :ignored)
    (#x10001 :ignored))
   ((0 0) (2 3) (3 1) (4 2) (9 32) (10 33) (11 34) (12 35) (13 36))
   ((6 6) (#x1 1) (#x2 2) (#x100 4) (#x200 5) (#x400 6) (#x4 :ignored) (#x8 :ignored))
   ((41 41) (4 16) (9 17) (10 18) (11 19) (12 20) (13 21) (27 26))))

(defun bsd-set-option (s level name a n)
  "SetSockOpt of slot S -> 0, or -errno"
  (declare (type (unsigned-byte 32) s level name) (type (unsigned-byte 64) a n))
  (let* ((id (aref *bsd-sock* s)) (o (bsd-option level name)) (l (ash o -16)) (nm (logand o #xFFFF))
         (k (if (>= o bsd-opt-ignored) +net-opt-unknown+ (net-opt-kind l nm))))
    (declare (type (unsigned-byte 32) id o l nm k))
    (cond ((= o bsd-opt-none)
           (when (ipc-say-once (logior #xB5D00000 (logand name #xFFFF)))
             (ipc-say 1 "bsd: SetSockOpt of an option Horizon does not have, level 0x" (hex level 8) " name 0x"
                      (hex name 8) ": not set, and the program is told it is"))
           0)
          ((= o bsd-opt-ignored) 0)
          ((or (= k +net-opt-rcvtimeo+) (= k +net-opt-sndtimeo+))
           (let ((r (net-timeval (wrap 32 (min n 16)) 16 (if (>= n 8) (sext 64 (wr64 a)) 0)
                                 (if (>= n 16) (sext 64 (wr64 (+ a 8))) 0))))
             (declare (type (unsigned-byte 32) r))
             (bsd-net (if (= r +net-fail+) r (net-set-timeo id nm *net-opt-usec*)))))
          ((= k +net-opt-linger+)
           (if (< n 8) (- bsd-einval) (bsd-net (net-set-linger id (wr32 a) (wr32 (+ a 4))))))
          ((= k +net-opt-mreq+) (if (< n 8) (- bsd-einval) (bsd-net (net-setopt id l nm (bsd-be a 4)))))
          ((= k +net-opt-mreq6+) (if (< n 20) (- bsd-einval) (bsd-net (net-setopt id l nm 0))))
          ((< n 4) (- bsd-einval))
          ((= k +net-opt-addr4+) (bsd-net (net-setopt id l nm (bsd-be a 4))))
          (t (bsd-net (net-setopt id l nm (wr32 a)))))))

(defun bsd-get-option (s level name dst cap)
  "GetSockOpt of slot S into DST of CAP bytes -> the length, or -errno"
  (declare (type (unsigned-byte 32) s level name) (type (unsigned-byte 64) dst cap))
  (let* ((id (aref *bsd-sock* s)) (o (bsd-option level name)) (l (ash o -16)) (nm (logand o #xFFFF))
         (k (if (>= o bsd-opt-ignored) +net-opt-int+ (net-opt-kind l nm)))
         (r (if (>= o bsd-opt-ignored) (progn (setq *net-opt-value* 0) 0) (net-getopt id l nm)))
         (len (cond ((or (= k +net-opt-rcvtimeo+) (= k +net-opt-sndtimeo+)) 16) ((= k +net-opt-linger+) 8) (t 4))))
    (declare (type (unsigned-byte 32) id o l nm k r len))
    (cond ((= o bsd-opt-none) (- bsd-enoprotoopt))
          ((= r +net-fail+) (bsd-net r))
          (t (when (/= dst 0)
               (dotimes (i (min len cap))
                 (ww8 (+ dst i)
                      (cond ((= len 16)
                             (ldb (byte 8 (* 8 (mod i 8)))
                                  (if (< i 8) (floor *net-opt-usec* 1000000) (mod *net-opt-usec* 1000000))))
                            ((= len 8) (ldb (byte 8 (* 8 (mod i 4))) (if (< i 4) *net-opt-value* (net-linger-secs id))))
                            ((= k +net-opt-addr4+) (ldb (byte 8 (* 8 (- 3 i))) *net-opt-value*))
                            (t (ldb (byte 8 (* 8 i)) *net-opt-value*))))))
             len))))

;;; ---- the commands ---------------------------------------------------------------------------------

(defun bsd-socket (self domain type proto)
  "Socket and SocketExempt -> the descriptor, or -errno"
  (declare (type (unsigned-byte 32) self) (type (signed-byte 32) domain type proto))
  (let ((ty (logand (wrap 32 type) (logxor #xFFFFFFFF bsd-sock-flags)))
        (system (= (aref *obj-name* self) bsd-name-bsd-s)))
    (declare (type (unsigned-byte 32) ty))
    (cond ((and (/= domain bsd-af-inet) (/= domain bsd-af-inet6)) (- bsd-eafnosupport))
          ;; bsd:u: no raw or seqpacket sockets, except raw ICMP (Eden)
          ((and (not system) (or (= ty bsd-sock-seqpacket) (= ty bsd-sock-raw))
                (not (and (= ty bsd-sock-raw) (= domain bsd-af-inet) (= proto 1))))
           (ipc-say 2 "bsd: Socket type " (udec ty) " refused for bsd:u")
           (- bsd-einval))
          ((or (= ty 4) (= ty bsd-sock-seqpacket)) (- bsd-esocktnosupport))
          ((or (< ty bsd-sock-stream) (> ty bsd-sock-raw)) (- bsd-einval))
          (t (let ((id (net-open (if (= domain bsd-af-inet6) +net-inet6+ +net-inet+) ty (wrap 32 proto))))
               (declare (type (unsigned-byte 32) id))
               (if (= id +net-fail+)
                   (bsd-net id)
                   (progn (net-set-nonblock id (if (logbitp 29 (wrap 32 type)) 1 0))
                          (bsd-new self id))))))))

(defun bsd-accept (self s dst cap)
  "Accept on slot S, the peer to DST of CAP bytes -> the new descriptor, or -errno; one that would block a
   blocking listener waits (SO_RCVTIMEO)"
  (declare (type (unsigned-byte 32) self s) (type (unsigned-byte 64) dst cap))
  (setq *bsd-addr-len* 0)
  (let* ((id (aref *bsd-sock* s)) (e (net-accept id)))
    (declare (type (unsigned-byte 32) id e))
    (if (= e +net-fail+)
        (bsd-wait (bsd-net e) id nil (net-rcvtimeo id))
        (let ((fd (progn (net-set-nonblock e (net-nonblock id))       ; FreeBSD's: O_NONBLOCK taken
                         (setq *bsd-addr-len* (bsd-addr-out dst cap))
                         (bsd-new self e))))
          (declare (type (signed-byte 32) fd))
          (when (< fd 0) (setq *bsd-addr-len* 0))
          fd))))

(defun bsd-fcntl (s cmd arg)
  "Fcntl of slot S -> its value, or -errno"
  (declare (type (unsigned-byte 32) s) (type (signed-byte 32) cmd arg))
  (let ((id (aref *bsd-sock* s)))
    (declare (type (unsigned-byte 32) id))
    (cond ((= cmd 3) (if (= (net-nonblock id) 1) bsd-o-nonblock-nx 0))                         ; F_GETFL
          ((= cmd 4) (net-set-nonblock id (if (/= (logand (wrap 32 arg) (logior bsd-o-nonblock-nx bsd-o-nonblock)) 0)
                                              1 0)))                                          ; F_SETFL
          ((or (= cmd 1) (= cmd 2)) 0)                                                         ; F_GETFD, F_SETFD
          (t (- bsd-einval)))))

(defun bsd-ioctl (s request ia is oa os)
  "Ioctl of slot S: FIONBIO from the first in buffer (or out), FIONREAD to the first out buffer (or in) -> 0, or
   -errno"
  (declare (type (unsigned-byte 32) s request) (type (unsigned-byte 64) ia is oa os))
  (let ((id (aref *bsd-sock* s)))
    (declare (type (unsigned-byte 32) id))
    (cond ((= request bsd-fionbio)
           (let ((src (if (/= ia 0) ia oa)) (size (if (/= ia 0) is os)))
             (declare (type (unsigned-byte 64) src size))
             (if (and (/= src 0) (>= size 4)) (net-set-nonblock id (if (= (wr32 src) 0) 0 1)) (- bsd-efault))))
          ((= request bsd-fionread)
           (let ((v (net-pending id)))
             (declare (type (unsigned-byte 32) v))
             (cond ((= v +net-fail+) (bsd-net v))
                   ((and (/= oa 0) (>= os 4)) (ww32 oa v) 0)
                   ((and (/= ia 0) (>= is 4)) (ww32 ia v) 0)          ; an inout buffer
                   (t 0))))
          (t (when (ipc-say-once (logior #xB5E00000 (logand request #xFFFF)))
               (ipc-say 1 "bsd: Ioctl 0x" (hex request 8) " is not implemented: EINVAL"))
             (- bsd-einval)))))

;;; ---- Poll and Select ------------------------------------------------------------------------------

(defun bsd-poll-in (e)
  "FreeBSD's poll bits E (abi/bsd_poll.inc) as the state's: IN with RDNORM, PRI with RDBAND"
  (declare (type (unsigned-byte 32) e))
  (logior (if (/= (logand e #x41) 0) +net-pollin+ 0) (if (/= (logand e #x82) 0) +net-pollpri+ 0)
          (if (/= (logand e #x104) 0) +net-pollout+ 0)))

(defun bsd-poll-out (got want)
  "the state's bits GOT as FreeBSD's, for an entry that asked for WANT"
  (declare (type (unsigned-byte 32) got want))
  (logior (if (logbitp 0 got) (logand want #x41) 0) (if (logbitp 1 got) (logand want #x82) 0)
          (if (logbitp 2 got) (logand want #x104) 0)
          (logand got (logior +net-pollerr+ +net-pollhup+ +net-pollnval+))))

(defun bsd-poll-wait (n timeout)
  "a Poll or Select with N ready: when none is, and TIMEOUT (microseconds; #xFFFFFFFFFFFFFFFF: none) is not 0,
   the request parks for it -> N"
  (declare (type (signed-byte 32) n) (type (unsigned-byte 64) timeout))
  (cond ((or (/= n 0) (= timeout 0)) n)
        ((request-late-p) (setq *bsd-late* (+ *bsd-late* 1)) n)
        (t (setq *bsd-parked* (+ *bsd-parked* 1))
           (request-park bsd-park-word (if (= timeout #xFFFFFFFFFFFFFFFF) 0 timeout))
           n)))

(defun bsd-poll (self nfds timeout ia is oa os)
  "Poll of NFDS pollfds (8 bytes each: fd, events, revents) at IA into OA, TIMEOUT ms (negative: none) -> the
   count with events, or -errno. A negative fd is left out (POSIX); one not open is NVAL, and the call does
   not wait"
  (declare (type (unsigned-byte 32) self) (type (signed-byte 32) nfds timeout) (type (unsigned-byte 64) ia is oa os))
  (if (or (< nfds 0) (> nfds +net-poll-most+) (= ia 0) (< is (* 8 nfds)) (and (/= oa 0) (< os (* 8 nfds))))
      (- bsd-einval)
      (let ((n 0) (bad 0))
        (declare (type (signed-byte 32) n bad))
        (net-poll-clear)
        (dotimes (i nfds)
          (let* ((fd (sext 32 (wr32 (+ ia (* 8 i))))) (s (bsd-slot self fd)))
            (declare (type (signed-byte 32) fd) (type (unsigned-byte 32) s))
            (net-poll-add (if (= s bsd-slots) +net-sockets+ (aref *bsd-sock* s))
                          (bsd-poll-in (logand (wr32 (+ ia (* 8 i) 4)) #xFFFF)))))
        (net-poll)
        (dotimes (i nfds)
          (let* ((fd (sext 32 (wr32 (+ ia (* 8 i))))) (want (logand (wr32 (+ ia (* 8 i) 4)) #xFFFF))
                 (rev (cond ((< fd 0) 0)
                            ((= (aref *net-poll-id* i) +net-sockets+) (setq bad 1) +net-pollnval+)
                            (t (bsd-poll-out (aref *net-poll-got* i) want)))))
            (declare (type (signed-byte 32) fd) (type (unsigned-byte 32) want rev))
            (unless (= rev 0) (setq n (+ n 1)))
            (when (/= oa 0)
              (ww32 (+ oa (* 8 i)) (wrap 32 fd))
              (ww32 (+ oa (* 8 i) 4) (logior want (ash rev 16))))))
        (bsd-poll-wait n (cond ((/= bad 0) 0) ((< timeout 0) #xFFFFFFFFFFFFFFFF) (t (* 1000 timeout)))))))

(defun bsd-select (self nfds tv ins outs)
  "Select of NFDS descriptors: the three sets in at INS (read, write, error: address and size, 6 words), out at
   OUTS, the timeval at TV (sec, usec, is_null) -> the count of bits set, or -errno"
  (declare (type (unsigned-byte 32) self) (type (signed-byte 32) nfds) (type (unsigned-byte 64) tv)
           (type (simple-array (unsigned-byte 64) (6)) ins outs))
  (if (or (< nfds 0) (> nfds bsd-max-fd))
      (- bsd-einval)
      (let ((r 0))
        (declare (type (signed-byte 32) r))
        (net-poll-clear)
        (dotimes (fd nfds)
          (let ((ev 0))
            (declare (type (unsigned-byte 32) ev))
            (dotimes (k 3)
              (let ((a (aref ins (* 2 k))) (size (aref ins (+ 1 (* 2 k)))))
                (declare (type (unsigned-byte 64) a size))
                (when (and (/= a 0) (< (ash fd -3) size) (logbitp (logand fd 7) (wr8 (+ a (ash fd -3)))))
                  (setq ev (logior ev (cond ((= k 0) +net-pollin+) ((= k 1) +net-pollout+) (t +net-pollpri+)))))))
            (unless (= ev 0)
              (let ((s (bsd-slot self fd)))
                (declare (type (unsigned-byte 32) s))
                (if (= s bsd-slots)
                    (setq r (- bsd-ebadf))
                    (net-poll-add (aref *bsd-sock* s) ev))))))
        (if (< r 0)
            r
            (let ((n 0) (k 0))
              (declare (type (signed-byte 32) n) (type (unsigned-byte 32) k))
              (net-poll)
              (dotimes (j 3)
                (let ((a (aref outs (* 2 j))) (size (aref outs (+ 1 (* 2 j)))))
                  (declare (type (unsigned-byte 64) a size))
                  (when (/= a 0) (dotimes (i size) (ww8 (+ a i) 0)))))
              ;; the entries were added in descriptor order: walk the descriptors again to name them
              (dotimes (fd nfds)
                (let ((ev 0))
                  (declare (type (unsigned-byte 32) ev))
                  (dotimes (j 3)
                    (let ((a (aref ins (* 2 j))) (size (aref ins (+ 1 (* 2 j)))))
                      (declare (type (unsigned-byte 64) a size))
                      (when (and (/= a 0) (< (ash fd -3) size) (logbitp (logand fd 7) (wr8 (+ a (ash fd -3)))))
                        (setq ev (logior ev (ash 1 j))))))
                  (unless (= ev 0)
                    (let ((got (aref *net-poll-got* k)))
                      (declare (type (unsigned-byte 32) got))
                      (dotimes (j 3)
                        (when (and (logbitp j ev)
                                   (/= (logand got (cond ((= j 0) (logior +net-pollin+ +net-pollhup+ +net-pollerr+))
                                                            ((= j 1) (logior +net-pollout+ +net-pollhup+ +net-pollerr+))
                                                            (t +net-pollpri+)))
                                       0))
                          (setq n (+ n 1))
                          (let ((a (aref outs (* 2 j))) (size (aref outs (+ 1 (* 2 j)))))
                            (declare (type (unsigned-byte 64) a size))
                            (when (and (/= a 0) (< (ash fd -3) size))
                              (ww8 (+ a (ash fd -3)) (logior (wr8 (+ a (ash fd -3))) (ash 1 (logand fd 7)))))))))
                    (setq k (+ k 1)))))
              (bsd-poll-wait n (if (/= (wr8 (+ tv 16)) 0)
                                   #xFFFFFFFFFFFFFFFF
                                   (+ (* 1000000 (wr64 tv)) (wr64 (+ tv 8))))))))))

(declaim (type (simple-array (unsigned-byte 64) (6)) *bsd-sel-in* *bsd-sel-out*))
(defparameter *bsd-sel-in* (make-array 6 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *bsd-sel-out* (make-array 6 :element-type '(unsigned-byte 64) :initial-element 0))

;; the slot of descriptor FD into S, else -EBADF in the reply
(defmacro bsd-with ((s fd) ret err &body body)
  `(let ((,s (bsd-slot self ,fd)))
     (declare (type (unsigned-byte 32) ,s))
     (if (= ,s bsd-slots) (bsd-reply (- bsd-ebadf) ,ret ,err) (progn ,@body))))

(defmacro bsd-with-len ((s fd) ret err out-len &body body)
  `(let ((,s (bsd-slot self ,fd)))
     (declare (type (unsigned-byte 32) ,s))
     (if (= ,s bsd-slots) (bsd-reply-len (- bsd-ebadf) 0 ,ret ,err ,out-len) (progn ,@body))))

(defipc-command "nn::socket::sf::IClient" 0 "RegisterClient"
  :args ((config "nn::socket::sf::LibraryConfigData") (pid pid) (transfer-memory-size u64))
  :handles ((transfer-memory copy))
  :outs ((bsd-errno u32))
  (setq bsd-errno 0) rc-ok)

(defipc-command "nn::socket::sf::IClient" 1 "StartMonitoring"
  :args ((pid pid))
  (setq *bsd-monitor-pid* pid) rc-ok)

(defipc-command "nn::socket::sf::IClient" 2 "Socket"
  :args ((domain i32) (type i32) (protocol i32))
  :outs ((ret i32) (bsd-errno u32))
  (bsd-reply (bsd-socket self domain type protocol) ret bsd-errno))

(defipc-command "nn::socket::sf::IClient" 3 "SocketExempt"
  :args ((domain i32) (type i32) (protocol i32))
  :outs ((ret i32) (bsd-errno u32))
  (bsd-reply (bsd-socket self domain type protocol) ret bsd-errno))

(defipc-command "nn::socket::sf::IClient" 4 "Open"
  :args ((flags u32))
  :buffers ((path #x21))
  :outs ((ret i32) (bsd-errno u32))
  (bsd-reply (- bsd-enoent) ret bsd-errno))

; no devices
(defipc-command "nn::socket::sf::IClient" 5 "Select"
  :args ((nfds i32) (timeout "nn::socket::sf::SelectTimeval"))
  :buffers ((readfds-in #x21) (writefds-in #x21) (errorfds-in #x21) (readfds-out #x22) (writefds-out #x22)
            (errorfds-out #x22))
  :outs ((ret i32) (bsd-errno u32))
  (progn (setf (aref *bsd-sel-in* 0) readfds-in (aref *bsd-sel-in* 1) readfds-in-size
               (aref *bsd-sel-in* 2) writefds-in (aref *bsd-sel-in* 3) writefds-in-size
               (aref *bsd-sel-in* 4) errorfds-in (aref *bsd-sel-in* 5) errorfds-in-size
               (aref *bsd-sel-out* 0) readfds-out (aref *bsd-sel-out* 1) readfds-out-size
               (aref *bsd-sel-out* 2) writefds-out (aref *bsd-sel-out* 3) writefds-out-size
               (aref *bsd-sel-out* 4) errorfds-out (aref *bsd-sel-out* 5) errorfds-out-size)
         (bsd-reply (bsd-select self nfds timeout *bsd-sel-in* *bsd-sel-out*) ret bsd-errno)))

(defipc-command "nn::socket::sf::IClient" 6 "Poll"
  :args ((nfds i32) (timeout i32))
  :buffers ((fds-in #x21) (fds-out #x22))
  :outs ((ret i32) (bsd-errno u32))
  (if (= nfds 0)
      (progn (setq ret -1 bsd-errno 0) rc-ok)                              ; Eden: no entries, -1 and errno 0
      (bsd-reply (bsd-poll self nfds timeout fds-in fds-in-size fds-out fds-out-size) ret bsd-errno)))

;; sysctl tree absent -> EOPNOTSUPP (ScarletNX bsd.c)
(defipc-command "nn::socket::sf::IClient" 7 "Sysctl"
  :buffers ((name #x21) (old-value #x22) (new-value #x21))
  :outs ((ret i32) (bsd-errno u32) (old-length u32))
  (setq old-length 0)
  (bsd-reply (- bsd-eopnotsupp) ret bsd-errno))

(defipc-command "nn::socket::sf::IClient" 8 "Recv"
  :args ((fd i32) (flags i32))
  :buffers ((message #x22))
  :outs ((ret i32) (bsd-errno u32))
  (bsd-with (s fd) ret bsd-errno
    (bsd-reply (bsd-recv s message message-size (wrap 32 flags) 0 0) ret bsd-errno)))

(defipc-command "nn::socket::sf::IClient" 9 "RecvFrom"
  :args ((fd i32) (flags i32))
  :buffers ((message #x22) (addr #x22))
  :outs ((ret i32) (bsd-errno u32) (addrlen u32))
  (bsd-with-len (s fd) ret bsd-errno addrlen
    (let ((r (bsd-recv s message message-size (wrap 32 flags) addr addr-size)))
      (declare (type (signed-byte 32) r))
      (bsd-reply-len r *bsd-addr-len* ret bsd-errno addrlen))))

(defipc-command "nn::socket::sf::IClient" 10 "Send"
  :args ((fd i32) (flags i32))
  :buffers ((message #x21))
  :outs ((ret i32) (bsd-errno u32))
  (bsd-with (s fd) ret bsd-errno
    (bsd-reply (bsd-send s message message-size (wrap 32 flags) 0 0) ret bsd-errno)))

(defipc-command "nn::socket::sf::IClient" 11 "SendTo"
  :args ((fd i32) (flags i32))
  :buffers ((message #x21) (addr #x21))
  :outs ((ret i32) (bsd-errno u32))
  (bsd-with (s fd) ret bsd-errno
    (bsd-reply (bsd-send s message message-size (wrap 32 flags) addr addr-size) ret bsd-errno)))

(defipc-command "nn::socket::sf::IClient" 12 "Accept"
  :args ((fd i32))
  :buffers ((addr #x22))
  :outs ((ret i32) (bsd-errno u32) (addrlen u32))
  (bsd-with-len (s fd) ret bsd-errno addrlen
    (let ((r (bsd-accept self s addr addr-size)))
      (declare (type (signed-byte 32) r))
      (bsd-reply-len r *bsd-addr-len* ret bsd-errno addrlen))))

(defipc-command "nn::socket::sf::IClient" 13 "Bind"
  :args ((fd i32))
  :buffers ((addr #x21))
  :outs ((ret i32) (bsd-errno u32))
  (bsd-with (s fd) ret bsd-errno
    (bsd-reply (let ((r (bsd-addr-in addr addr-size)))
                 (declare (type (signed-byte 32) r))
                 (if (< r 0) r (bsd-net (net-bind (aref *bsd-sock* s)))))
               ret bsd-errno)))

(defipc-command "nn::socket::sf::IClient" 14 "Connect"
  :args ((fd i32))
  :buffers ((addr #x21))
  :outs ((ret i32) (bsd-errno u32))
  (bsd-with (s fd) ret bsd-errno
    (bsd-reply (let ((r (bsd-addr-in addr addr-size)))
                 (declare (type (signed-byte 32) r))
                 ;; a connect on the host's network that is under way parks as a recv does
                 (if (< r 0)
                     r
                     (let ((id (aref *bsd-sock* s)))
                       (declare (type (unsigned-byte 32) id))
                       (bsd-wait (bsd-net (net-connect id)) id nil (net-sndtimeo id)))))
               ret bsd-errno)))

(defipc-command "nn::socket::sf::IClient" 15 "GetPeerName"
  :args ((fd i32))
  :buffers ((addr #x22))
  :outs ((ret i32) (bsd-errno u32) (addrlen u32))
  (bsd-with-len (s fd) ret bsd-errno addrlen
    (let ((r (bsd-net (net-peer-name (aref *bsd-sock* s)))))
      (declare (type (signed-byte 32) r))
      (bsd-reply-len r (if (< r 0) 0 (bsd-addr-out addr addr-size)) ret bsd-errno addrlen))))

(defipc-command "nn::socket::sf::IClient" 16 "GetSockName"
  :args ((fd i32))
  :buffers ((addr #x22))
  :outs ((ret i32) (bsd-errno u32) (addrlen u32))
  (bsd-with-len (s fd) ret bsd-errno addrlen
    (let ((r (bsd-net (net-name (aref *bsd-sock* s)))))
      (declare (type (signed-byte 32) r))
      (bsd-reply-len r (if (< r 0) 0 (bsd-addr-out addr addr-size)) ret bsd-errno addrlen))))

(defipc-command "nn::socket::sf::IClient" 17 "GetSockOpt"
  :args ((fd i32) (level i32) (option-name i32))
  :buffers ((option-value #x22))
  :outs ((ret i32) (bsd-errno u32) (option-len u32))
  (bsd-with-len (s fd) ret bsd-errno option-len
    (let ((r (bsd-get-option s (wrap 32 level) (wrap 32 option-name) option-value option-value-size)))
      (declare (type (signed-byte 32) r))
      (bsd-reply-len (if (< r 0) r 0) (if (< r 0) 0 r) ret bsd-errno option-len))))

(defipc-command "nn::socket::sf::IClient" 18 "Listen"
  :args ((fd i32) (backlog i32))
  :outs ((ret i32) (bsd-errno u32))
  (bsd-with (s fd) ret bsd-errno
    (bsd-reply (bsd-net (net-listen (aref *bsd-sock* s) (if (< backlog 0) 0 (wrap 32 backlog)))) ret bsd-errno)))

(defipc-command "nn::socket::sf::IClient" 19 "Ioctl"
  :args ((fd i32) (request u32) (bufcount i32))
  :buffers ((in0 #x21) (in1 #x21) (in2 #x21) (in3 #x21) (out0 #x22) (out1 #x22) (out2 #x22) (out3 #x22))
  :outs ((ret i32) (bsd-errno u32))
  (bsd-with (s fd) ret bsd-errno
    (bsd-reply (bsd-ioctl s request in0 in0-size out0 out0-size) ret bsd-errno)))

(defipc-command "nn::socket::sf::IClient" 20 "Fcntl"
  :args ((fd i32) (cmd i32) (arg i32))
  :outs ((ret i32) (bsd-errno u32))
  (bsd-with (s fd) ret bsd-errno (bsd-reply (bsd-fcntl s cmd arg) ret bsd-errno)))

(defipc-command "nn::socket::sf::IClient" 21 "SetSockOpt"
  :args ((fd i32) (level i32) (option-name i32))
  :buffers ((option-value #x21))
  :outs ((ret i32) (bsd-errno u32))
  (bsd-with (s fd) ret bsd-errno
    (bsd-reply (bsd-set-option s (wrap 32 level) (wrap 32 option-name) option-value option-value-size)
               ret bsd-errno)))

(defipc-command "nn::socket::sf::IClient" 22 "Shutdown"
  :args ((fd i32) (how i32))
  :outs ((ret i32) (bsd-errno u32))
  (bsd-with (s fd) ret bsd-errno
    (bsd-reply (bsd-net (net-shutdown (aref *bsd-sock* s) (wrap 32 how))) ret bsd-errno)))

(defipc-command "nn::socket::sf::IClient" 23 "ShutdownAllSockets"
  :args ((how i32))
  :outs ((ret i32) (bsd-errno u32))
  (bsd-reply 0 ret bsd-errno))

(defipc-command "nn::socket::sf::IClient" 24 "Write"
  :args ((fd i32))
  :buffers ((message #x21))
  :outs ((ret i32) (bsd-errno u32))
  (bsd-with (s fd) ret bsd-errno (bsd-reply (bsd-send s message message-size 0 0 0) ret bsd-errno)))

(defipc-command "nn::socket::sf::IClient" 25 "Read"
  :args ((fd i32))
  :buffers ((message #x22))
  :outs ((ret i32) (bsd-errno u32))
  (bsd-with (s fd) ret bsd-errno (bsd-reply (bsd-recv s message message-size 0 0 0) ret bsd-errno)))

(defipc-command "nn::socket::sf::IClient" 26 "Close"
  :args ((fd i32))
  :outs ((ret i32) (bsd-errno u32))
  (bsd-with (s fd) ret bsd-errno (bsd-release s) (bsd-reply 0 ret bsd-errno)))

;; bsd:s only (Eden): a second descriptor of the same socket
(defipc-command "nn::socket::sf::IClient" 27 "DuplicateSocket"
  :args ((fd i32) (reserved u64))
  :outs ((ret i32) (bsd-errno u32))
  (if (/= (aref *obj-name* self) bsd-name-bsd-s)
      (bsd-reply (- bsd-einval) ret bsd-errno)
      (bsd-with (s fd) ret bsd-errno
        (bsd-reply (bsd-new self (aref *bsd-sock* s)) ret bsd-errno))))

(defipc-command "nn::socket::sf::IClient" 31 "EventFd"
  :args ((initval u64) (flags u32))
  :outs ((ret i32) (bsd-errno u32))
  (if (/= (logand flags (logxor #xFFFFFFFF bsd-efd-flags)) 0)
      (bsd-reply (- bsd-einval) ret bsd-errno)
      (let ((id (net-eventfd initval (if (/= (logand flags bsd-efd-semaphore) 0) 1 0))))
        (declare (type (unsigned-byte 32) id))
        (if (= id +net-fail+)
            (bsd-reply (bsd-net id) ret bsd-errno)
            (progn
              (when (/= (logand flags (logior bsd-efd-nonblock bsd-o-nonblock-nx)) 0)
                (net-set-nonblock id 1))
              (bsd-reply (bsd-new self id) ret bsd-errno))))))

(defipc-command "nn::socket::sf::IClient" 32 "RegisterResourceStatisticsName"
  :args ((pid pid))
  :buffers ((name #x21))
  :outs ((ret i32) (bsd-errno u32))
  (setq ret 0 bsd-errno 0) rc-ok)

(defipc-command "nn::socket::sf::IClient" 33 "RegisterClientShared"
  :args ((config "nn::socket::sf::LibraryConfigData") (pid pid) (work-buffer-size u64))
  :outs ((bsd-errno u32))
  (setq bsd-errno 0) rc-ok)

(defipc-command "nn::socket::sf::IClient" 36 "RegisterClientOunce"
  :args ((pid pid) (version u32))
  :outs ((bsd-errno u32))
  (setq bsd-errno 0) rc-ok)

(defun bsd-unknown (o)
  "a command bsd does not have: -1 and EOPNOTSUPP, in the result a socket command starts with"
  (declare (type (unsigned-byte 32) o))
  (when (ipc-say-once (logior (ash (+ (aref *obj-iface* o) 1) 16) (logand *rq-cmd* #xFFFF)))
    (ipc-say 1 "bsd: [not implemented] cmd " (udec *rq-cmd*) " -> EOPNOTSUPP"))
  (out-put 0 4 #xFFFFFFFF)
  (out-put 4 4 bsd-eopnotsupp)
  (setq *rp-size* 8)
  rc-ok)

(defipc-fallback "bsd_unknown" bsd-unknown)

;;; ---- promoted bsd family commands [UNVERIFIED] --------------------------------------------

(declaim
  (type (unsigned-byte 64) *sh-sock-core-mask*)
)

(defparameter *sh-sock-core-mask* 0)

(defun bsd-extra-reset ()
  "reset bsd batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *sh-sock-core-mask* 0)
  nil)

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

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 2 "CancelIf"
  :args ((pid pid) (in-raw (bytes #x30 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 6 "AddStaticArpEntry"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 7 "RemoveArpEntry"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 8 "LookupArpEntry"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 9 "LookupArpEntry2"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 10 "ClearArpEntries"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 11 "ClearArpEntries2"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 12 "PrintArpEntries"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 13 "Cmd13"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 14 "Cmd14"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 15 "Cmd15"
  :args ((pid pid))
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 16 "Cmd16"
  :args ((pid pid))
  :buffers ((buf0 #x5) (buf1 #x6))
  (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 17 "Cmd17"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 18 "Cmd18"
  :args ((pid pid))
  :buffers ((buf0 #x5) (buf1 #x6) (buf2 #x6) (buf3 #x6))
  (sysmisc-zero-buf buf1 buf1-size) (sysmisc-zero-buf buf2 buf2-size) (sysmisc-zero-buf buf3 buf3-size) rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 19 "Cmd19"
  :args ((pid pid))
  :buffers ((buf0 #x5) (buf1 #x6))
  (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 20 "Cmd20"
  :args ((pid pid))
  :buffers ((buf0 #x5) (buf1 #x6))
  (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 21 "Cmd21"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x6))
  (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 22 "Cmd22"
  :args ((pid pid))
  :buffers ((buf0 #x5) (buf1 #x6) (buf2 #x5))
  (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 23 "Cmd23"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 24 "Cmd24"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 50 "Cmd50"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 51 "Cmd51"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 52 "Cmd52"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 53 "Cmd53"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 54 "Cmd54"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 55 "Cmd55"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 56 "Cmd56"
  :args ((pid pid))
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 57 "Cmd57"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 58 "Cmd58"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 100 "Cmd100"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::socket::sf::IClient" 28 "GetResourceStatistics"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x22) (buf1 #x21))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::socket::sf::IClient" 29 "RecvMMsg"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::socket::sf::IClient" 30 "SendMMsg"
  :args ((in-raw (bytes #xC 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::socket::sf::IClient" 34 "GetSocketStatistics"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::socket::sf::IClient" 35 "NifIoctl"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x21) (buf1 #x22))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::socket::sf::IClient" 37 "SetSocketBufferAttribute"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::socket::sf::IClient" 38 "Cmd38"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x21))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::socket::sf::IClient" 39 "NoSfEventFd"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::socket::sf::IClient" 40 "ShutdownAllSockets_40"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x21))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::socket::sf::IClient" 41 "Cmd41"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy) (out-handle1 copy) (out-handle2 copy) (out-handle3 copy) (out-handle4 copy) (out-handle5 copy))
  (sysh-zero-out out-raw 8) (sysh-events out-handle0 out-handle1 out-handle2 out-handle3 out-handle4 out-handle5))

(defipc-command "nn::socket::sf::IClient" 42 "SendMMsgNoMem"
  :buffers ((buf0 #x21) (buf1 #x21) (buf2 #x21) (buf3 #x21) (buf4 #x21) (buf5 #x21) (buf6 #x21) (buf7 #x21))
  :outs ((out-raw (bytes #x24 4)))
  (sysh-zero-out out-raw 36) rc-ok)

(defipc-command "nn::socket::sf::IClient" 43 "RecvMMsgNoMem"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x21) (buf1 #x22) (buf2 #x22) (buf3 #x22) (buf4 #x22) (buf5 #x22) (buf6 #x22) (buf7 #x22))
  :outs ((out-raw (bytes #x24 4)))
  (sysmisc-zero-buf buf1 buf1-size) (sysmisc-zero-buf buf2 buf2-size) (sysmisc-zero-buf buf3 buf3-size) (sysmisc-zero-buf buf4 buf4-size) (sysmisc-zero-buf buf5 buf5-size) (sysmisc-zero-buf buf6 buf6-size) (sysmisc-zero-buf buf7 buf7-size) (sysh-zero-out out-raw 36) rc-ok)

(defipc-command "nn::socket::sf::IClient" 200 "SetThreadCoreMask"
  :args ((in-raw (bytes #x8 8)))
  (setq *sh-sock-core-mask* (wr64 in-raw)) rc-ok)

(defipc-command "nn::socket::sf::IClient" 201 "GetThreadCoreMask"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sh-sock-core-mask*) rc-ok)
