;;;; soc.lisp - soc:U, the console's BSD sockets, on the network state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After ScarletNX's src/3ds/services/soc.c [SCARLETNX] and Azahar's
;;;; src/core/hle/service/soc/soc_u.cpp [AZAHAR], whose wire they both follow
;;;; (unverified on a console). The sockets are the network state's
;;;; (src/lib/net.lisp), on the run's backend (--net, loop by default: the
;;;; console's loopback alone), and a name is an address written as numbers.
;;;;
;;;;   * A descriptor is 1 to 32; soc:U answers a bad one with 0xD8E07007 and
;;;;     any call before InitializeSockets with 0xD8E07006, as the result.
;;;;   * A call's own answer is word 2: a count, a descriptor, or the
;;;;     console's error, negative (Azahar's error_map, libctru's
;;;;     _net_error_code_map): EAGAIN -6, EADDRINUSE -3, ECONNREFUSED -14...
;;;;   * The console's sockaddr is 8 bytes: its length, the family (2), the
;;;;     port and the address as the network orders them. Its pollfd is 12:
;;;;     the descriptor, the events, what came (read 1, priority 4, write 8,
;;;;     libctru's POLLOUT 0x10, error 0x20, hang-up 0x40, a bad descriptor
;;;;     0x80), from the state's bits (Linux's). MSG_PEEK is 2, MSG_DONTWAIT 4; fcntl's O_NONBLOCK is 4.
;;;;   * A call that would block a socket the game left blocking parks its
;;;;     thread (ipc.lisp's IPC-PARK) until a socket changes, then asks again,
;;;;     as a console's thread waits in the socket module while the others run.
;;;;     A poll's timeout ends its wait, and its last asking answers with what
;;;;     is ready then.
;;;;   * Socket options: SO_TYPE and SO_ERROR are answered; the others the
;;;;     console names are kept and given back, with no effect on the sockets,
;;;;     said once each.
;;;;
;;;; The reply goes over the request, so each body reads every word it needs
;;;; before it writes one.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::soc" :services ("soc:U" "soc:P") :commands ())

(defconstant +soc-not-started+ #xD8E07006)
(defconstant +soc-bad-descriptor+ #xD8E07007)
(defconstant +soc-started+ #xC8A0700B)

(declaim (type (simple-array u32 (32)) *soc-open* *soc-nbio* *soc-opt-level* *soc-opt-name* *soc-opt-value*)
         (type u32 *soc-started* *soc-scratch* *soc-calls* *soc-parks* *soc-addr*))
(defparameter *soc-open* (make-array 32 :element-type 'u32 :initial-element 0))   ; the game holds the socket
(defparameter *soc-nbio* (make-array 32 :element-type 'u32 :initial-element 0))   ; O_NONBLOCK
;; the options kept: 32 of them, a level, a name and a word each (a level of 0 and a name of 0 is free)
(defparameter *soc-opt-level* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *soc-opt-name* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *soc-opt-value* (make-array 32 :element-type 'u32 :initial-element 0))
(defparameter *soc-started* 0)
(defparameter *soc-scratch* 0)                  ; 2 KiB of the staging area: addresses and pollfds on their way
(defparameter *soc-calls* 0)
(defparameter *soc-parks* 0)
(defparameter *soc-addr* 0)                     ; the address a name written as numbers gives

(defun soc-reset ()
  (net-reset)
  (loopnet-reset)
  (when (= *soc-scratch* 0) (setq *soc-scratch* (stage-alloc #x800)))
  (dotimes (i 32) (setf (aref *soc-open* i) 0 (aref *soc-opt-level* i) 0 (aref *soc-opt-name* i) 0))
  (setq *soc-started* 0 *soc-calls* 0 *soc-parks* 0)
  nil)

;;; ---- the wire ------------------------------------------------------------------------------------

(defun soc-error (e)
  "the state's error E (Linux's numbers) as the console's, negative [AZAHAR] (error_map)"
  (declare (type u32 e))
  (wrap 32 (- 0 (case e
                  (9 8) (11 6) (13 2) (22 28) (24 33) (32 66) (89 17) (90 35) (95 63) (98 3) (99 4) (100 38)
                  (101 40) (103 13) (104 15) (105 42) (106 30) (107 56) (110 76) (111 14) (113 23) (114 7) (115 26)
                  (t (say 0 "ctr: soc:U: the network's error " (udec e) " has no number of the console's: the "
                          "game hears EINVAL (-28)")
                     28)))))

(defun soc-value (v)
  "a state call's answer V as word 2: V, or the console's error"
  (declare (type u32 v))
  (if (= v +net-fail+) (soc-error *net-error*) v))

(defun soc-reply (normal translate result)
  "the reply's header and RESULT"
  (declare (type u32 normal translate result))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 result)
  nil)

(defun soc-answer (v)
  "the reply of a call whose answer is word 2 alone"
  (declare (type u32 v))
  (soc-reply 2 0 0)
  (out 2 v)
  nil)

(defun soc-static-out (id src n word)
  "N bytes at guest address SRC into the caller's static receive buffer ID, at most its size, and its
   descriptor at words WORD and WORD + 1 of the reply"
  (declare (type u32 id src n word))
  (let* ((to (receive-buffer id)) (m (if (= to 0) 0 (min n (receive-size id)))))
    (declare (type u32 to m))
    (unless (= m 0) (guest-move to src m))
    (out word (logior (ash m 14) (ash id 10) 2))
    (out (+ word 1) to))
  nil)

(defun soc-addr-in (word)
  "the console's sockaddr in the static buffer whose descriptor is word WORD of the request: T with
   *LOOPNET-ADDR* and *LOOPNET-PORT* set; NIL when it is not an IPv4 one of 8 bytes or more"
  (declare (type u32 word))
  (let ((at (in (+ word 1))) (size (ash (in word) -14)))
    (declare (type u32 at size))
    (if (or (< size 8) (/= (rd8 (+ at 1)) 2))
        nil
        (progn (net-addr-v4 (logior (ash (rd8 (+ at 4)) 24) (ash (rd8 (+ at 5)) 16) (ash (rd8 (+ at 6)) 8)
                                    (rd8 (+ at 7)))
                            (logior (ash (rd8 (+ at 2)) 8) (rd8 (+ at 3))))
               t))))

(defun soc-addr-put (ea addr port)
  "the console's sockaddr of ADDR:PORT at EA (8 bytes)"
  (declare (type u32 ea addr port))
  (wr8 ea 8) (wr8 (+ ea 1) 2)
  (wr8 (+ ea 2) (ldb (byte 8 8) port)) (wr8 (+ ea 3) (ldb (byte 8 0) port))
  (dotimes (k 4) (wr8 (+ ea 4 k) (ldb (byte 8 (- 24 (* 8 k))) addr)))
  nil)

;;; ---- descriptors and waits -----------------------------------------------------------------------

(defun soc-socket (fd)
  "the state's socket of descriptor FD -> its number; 32 with the reply written (a call before
   InitializeSockets, a descriptor the game does not hold)"
  (declare (type u32 fd))
  (cond ((= *soc-started* 0) (soc-reply 1 0 +soc-not-started+) 32)
        ((or (= fd 0) (> fd 32) (= (aref *soc-open* (- fd 1)) 0)) (soc-reply 1 0 +soc-bad-descriptor+) 32)
        (t (- fd 1))))

(defun soc-blocks-p (s v flags)
  "T when the answer V of socket S's call is EAGAIN and the call waits: S blocking, no MSG_DONTWAIT"
  (declare (type u32 s v flags))
  (and (= v +net-fail+) (= *net-error* 11) (= (aref *soc-nbio* s) 0) (not (logbitp 2 flags))))

(defun soc-held (s)
  "socket S the game's now: blocking, no option kept"
  (declare (type u32 s))
  (setf (aref *soc-open* s) 1 (aref *soc-nbio* s) 0)
  (dotimes (k 32)
    (when (and (/= (aref *soc-opt-level* k) 0) (= (ash (aref *soc-opt-name* k) -16) s))
      (setf (aref *soc-opt-level* k) 0 (aref *soc-opt-name* k) 0)))
  nil)

(defun soc-tick ()
  "the host's sockets polled (NET-TICK, on --net lan and host): when one's events changed, the parked
   requests are asked again"
  (when (net-tick) (ipc-wake-parked))
  nil)

(defun soc-park (until)
  "the request waits until a socket changes (or the tick UNTIL, 0 for none), then is asked again"
  (declare (type u64 until))
  (ipc-park until)
  (setq *soc-parks* (+ *soc-parks* 1))
  nil)

;;; ---- the commands --------------------------------------------------------------------------------

;; Socket(domain, type, protocol): AF_INET (2) alone, a stream (1) or datagrams (2), protocol 0
(defun soc-open ()
  (cond ((= *soc-started* 0) (soc-reply 1 0 +soc-not-started+))
        ((/= (in 1) 2) (soc-answer (soc-error-of 5)))
        ((and (/= (in 2) 1) (/= (in 2) 2)) (soc-answer (soc-error-of 69)))
        ((/= (in 3) 0) (soc-answer (soc-error-of 68)))
        (t (let ((s (net-open +net-inet+ (in 2) 0)))
             (declare (type u32 s))
             (unless (= s +net-fail+) (soc-held s))
             (soc-answer (if (= s +net-fail+) (soc-value s) (+ s 1))))))
  nil)

(defun soc-error-of (n)
  "the console's error number N, negative (one the loopback does not give)"
  (declare (type u32 n))
  (wrap 32 (- 0 n)))

;; Accept(fd, the room for the address): the new descriptor; the peer's sockaddr in static buffer 0
(defun soc-accept ()
  (let ((s (soc-socket (in 1))) (room (in 2)))
    (declare (type u32 s room))
    (unless (= s 32)
      (let ((e (net-accept s)))
        (declare (type u32 e))
        (if (soc-blocks-p s e 0)
            (soc-park 0)
            (progn
              (unless (= e +net-fail+)
                (soc-held e)
                (soc-addr-put *soc-scratch* (net-v4) *net-port*))
              (soc-reply 2 2 0)
              (out 2 (if (= e +net-fail+) (soc-value e) (+ e 1)))
              (soc-static-out 0 *soc-scratch* (if (= e +net-fail+) 0 (min 8 room)) 3))))))
  nil)

;; Bind and Connect(fd, the address's length; the sockaddr in static buffer 0, words 5 and 6)
(defun soc-bind-or-connect (connect)
  (declare (type u32 connect))
  (let ((s (soc-socket (in 1))))
    (declare (type u32 s))
    (unless (= s 32)
      (if (not (soc-addr-in 5))
          (soc-answer (soc-error-of 5))
          ;; a connect on the host's network that is under way parks as a recv does
          (let ((v (if (= connect 1) (net-connect s) (net-bind s))))
            (declare (type u32 v))
            (if (soc-blocks-p s v 0) (soc-park 0) (soc-answer (soc-value v)))))))
  nil)

;; RecvFrom (8: the bytes into static buffer 0, the sender's sockaddr into 1) and RecvFromOther (7: the bytes
;; into the mapped buffer at words 7 and 8, the sender into static buffer 0): (fd, length, flags, the
;; address's room)
(defun soc-recv (other)
  (declare (type u32 other))
  (let ((s (soc-socket (in 1))))
    (declare (type u32 s))
    (unless (= s 32)
      (let* ((flags (in 3)) (room (in 4)) (mapped-desc (in 7))
             (to (if (= other 1) (in 8) (receive-buffer 0)))
             (size (min (in 2) (if (= other 1) (ash mapped-desc -4) (if (= to 0) 0 (receive-size 0)))))
             (v (net-recv s to size (if (logbitp 1 flags) +net-msg-peek+ 0)))
             (from (if (and (/= v +net-fail+) (> room 0)) (min 8 room) 0)))
        (declare (type u32 flags room mapped-desc to size v from))
        (if (soc-blocks-p s v flags)
            (soc-park 0)
            (progn
              (unless (= from 0) (soc-addr-put *soc-scratch* (net-v4) *net-port*))
              (if (= other 1)
                  (progn (soc-reply 2 4 0)
                         (out 2 (soc-value v))
                         (soc-static-out 0 *soc-scratch* from 3)
                         (out 5 mapped-desc) (out 6 to))
                  (let ((got (if (= v +net-fail+) 0 v)))
                    (declare (type u32 got))
                    (soc-reply 3 4 0)
                    (out 2 (soc-value v))
                    (out 3 got)
                    (out 4 (logior (ash got 14) 2)) (out 5 to)
                    (soc-static-out 1 *soc-scratch* from 6))))))))
  nil)

;; SendTo (10: the bytes in static buffer 2 at words 7 and 8, the sockaddr in 1 at words 9 and 10) and
;; SendToOther (9: the sockaddr in static buffer 1 at words 7 and 8, the bytes in the mapped buffer at 9 and
;; 10): (fd, length, flags, the address's length)
(defun soc-send (other)
  (declare (type u32 other))
  (let ((s (soc-socket (in 1))))
    (declare (type u32 s))
    (unless (= s 32)
      (let* ((flags (in 3)) (has-to (if (> (in 4) 0) 1 0)) (mapped-desc (in 9))
             (data (if (= other 1) (in 10) (in 8)))
             (size (min (in 2) (if (= other 1) (ash mapped-desc -4) (ash (in 7) -14))))
             (bad (and (= has-to 1) (not (soc-addr-in (if (= other 1) 7 9)))))
             (v (if bad +net-fail+ (net-send s data size 0 has-to))))
        (declare (type u32 flags has-to mapped-desc data size v))
        (cond ((and (not bad) (soc-blocks-p s v flags)) (soc-park 0))
              ((= other 1) (soc-reply 2 2 0)
               (out 2 (if bad (soc-error-of 5) (soc-value v)))
               (out 3 mapped-desc) (out 4 data))
              (t (soc-answer (if bad (soc-error-of 5) (soc-value v))))))))
  nil)

(defun soc-close ()
  (let ((s (soc-socket (in 1))))
    (declare (type u32 s))
    (unless (= s 32)
      (setf (aref *soc-open* s) 0)
      (soc-answer (soc-value (net-close s)))))
  nil)

(defun soc-close-all ()
  (dotimes (i 32) (when (= (aref *soc-open* i) 1) (setf (aref *soc-open* i) 0) (net-close i)))
  nil)

;; GetSockName and GetPeerName(fd, the address's room): the sockaddr into static buffer 0
(defun soc-name (peer)
  (declare (type u32 peer))
  (let ((s (soc-socket (in 1))) (room (in 2)))
    (declare (type u32 s room))
    (unless (= s 32)
      (let ((v (if (= peer 1) (net-peer-name s) (net-name s))))
        (declare (type u32 v))
        (unless (= v +net-fail+) (soc-addr-put *soc-scratch* (net-v4) *net-port*))
        (soc-reply 2 2 0)
        (out 2 (soc-value v))
        (soc-static-out 0 *soc-scratch* (if (= v +net-fail+) 0 (min 8 room)) 3))))
  nil)

(defun soc-option-slot (s level name)
  "the slot keeping socket S's option LEVEL/NAME, or 32"
  (declare (type u32 s level name))
  (let ((r 32))
    (declare (type u32 r))
    (dotimes (k 32)
      (when (and (= r 32) (= (aref *soc-opt-level* k) (+ level 1)) (= (aref *soc-opt-name* k) (logior (ash s 16) name)))
        (setq r k)))
    r))

(defun soc-option-known-p (level name)
  "T for an option the console names [AZAHAR] (sockopt_map)"
  (declare (type u32 level name))
  (or (and (= level #xFFFF) (or (= name 4) (= name #x80) (= name #x100) (= name #x1001) (= name #x1002)
                                (= name #x1003) (= name #x1004) (= name #x1008) (= name #x1009)))
      (and (= level 0) (>= name 7) (<= name 12))
      (and (= level 6) (= name #x2001))))

;; GetSockOpt(fd, level, name, the value's room): the value into static buffer 0
(defun soc-getsockopt ()
  (let ((s (soc-socket (in 1))))
    (declare (type u32 s))
    (unless (= s 32)
      (let* ((level (in 2)) (name (in 3)) (k (soc-option-slot s level name))
             (v (cond ((not (soc-option-known-p level name)) (soc-error-of 51))
                      ((and (= level #xFFFF) (= name #x1008)) (wr32 *soc-scratch* (net-type s)) 0)
                      ((and (= level #xFFFF) (= name #x1009)) (wr32 *soc-scratch* 0) 0)
                      (t (wr32 *soc-scratch* (if (= k 32) 0 (aref *soc-opt-value* k))) 0)))
             (n (if (= v 0) (min 4 (in 4)) 0)))
        (declare (type u32 level name k v n))
        (soc-reply 3 2 0)
        (out 2 v)
        (out 3 n)
        (soc-static-out 0 *soc-scratch* n 4))))
  nil)

;; SetSockOpt(fd, level, name, the value's length; the value in a static buffer at words 7 and 8)
(defun soc-setsockopt ()
  (let ((s (soc-socket (in 1))))
    (declare (type u32 s))
    (unless (= s 32)
      (let* ((level (in 2)) (name (in 3)) (at (in 8))
             (value (if (>= (ash (in 7) -14) 4) (rd32 at) (if (>= (ash (in 7) -14) 1) (rd8 at) 0)))
             (k (soc-option-slot s level name)))
        (declare (type u32 level name at value k))
        (cond ((not (soc-option-known-p level name)) (soc-answer (soc-error-of 51)))
              ;; SO_TYPE and SO_ERROR are read alone: ENOPROTOOPT, as Linux's setsockopt answers
              ((and (= level #xFFFF) (or (= name #x1008) (= name #x1009))) (soc-answer (soc-error-of 51)))
              (t (when (= k 32)
                   (dotimes (j 32) (when (and (= k 32) (= (aref *soc-opt-level* j) 0)) (setq k j))))
                 (if (= k 32)
                     (soc-answer (soc-error-of 42))
                     (progn
                       (setf (aref *soc-opt-level* k) (+ level 1) (aref *soc-opt-name* k) (logior (ash s 16) name)
                             (aref *soc-opt-value* k) value)
                       (when (first-time-p (logior #x5C000000 (ash (logand level #xFF) 16) name))
                         (say 1 "ctr: soc:U: option " (hex level 4) "/" (hex name 4) " set to " (hex value 8)
                              ": kept for GetSockOpt, the socket behaves as before (once)"))
                       (soc-answer 0))))))))
  nil)

;; Fcntl(fd, command, argument): F_GETFL (3) and F_SETFL (4) with O_NONBLOCK (4), as Azahar's
(defun soc-fcntl ()
  (let ((s (soc-socket (in 1))))
    (declare (type u32 s))
    (unless (= s 32)
      (soc-answer (case (in 2)
                    (3 (if (= (aref *soc-nbio* s) 1) 4 0))
                    (4 (setf (aref *soc-nbio* s) (if (logbitp 2 (in 3)) 1 0)) 0)
                    (t (soc-error-of 28))))))
  nil)

(defun soc-shutdown ()
  (let ((s (soc-socket (in 1))))
    (declare (type u32 s))
    (unless (= s 32) (soc-answer (soc-value (net-shutdown s (in 2))))))
  nil)

;; Poll(the count, the timeout in ms (negative: none), the pollfds in a static buffer at words 5 and 6): the
;; count ready, the pollfds back in static buffer 0
(defun soc-poll ()
  (if (= *soc-started* 0)
      (soc-reply 1 0 +soc-not-started+)
      (let* ((n (min (in 1) 64 (floor (ash (in 5) -14) 12))) (timeout (in 2)) (at (in 6)) (ready 0)
             (final (ipc-timed-out-p)))
        (declare (type u32 n timeout at ready))
        (guest-move *soc-scratch* at (* n 12))
        (dotimes (k n)
          (let* ((e (+ *soc-scratch* (* k 12))) (fd (rd32 e)) (want (rd32 (+ e 4))) (got 0))
            (declare (type u32 e fd want got))
            (cond ((= fd #xFFFFFFFF) nil)
                  ((or (= fd 0) (> fd 32) (= (aref *soc-open* (- fd 1)) 0)) (setq got #x80))
                  (t (let ((p (net-events (- fd 1))))
                       (declare (type u32 p))
                       (when (and (/= (logand p +net-pollin+) 0) (logbitp 0 want)) (setq got 1))
                       ;; libctru's POLLOUT is 0x10 alone; the console's own 8
                       (when (and (/= (logand p +net-pollout+) 0) (logtest want #x18))
                         (setq got (logior got (if (and (logbitp 4 want) (not (logbitp 3 want))) #x10 8))))
                       (when (/= (logand p +net-pollerr+) 0) (setq got (logior got #x20)))
                       (when (/= (logand p +net-pollhup+) 0) (setq got (logior got #x40))))))
            (wr32 (+ e 8) got)
            (unless (= got 0) (setq ready (+ ready 1)))))
        (if (and (= ready 0) (/= timeout 0) (not final))
            (soc-park (if (logbitp 31 timeout) 0 (+ *ticks* (max 1 (ns-ticks (* timeout 1000000))))))
            (progn (soc-reply 2 2 0)
                   (out 2 ready)
                   (soc-static-out 0 *soc-scratch* (* n 12) 3)))))
  nil)

;; GetHostByName(the name's length, the answer's room; the name in a static buffer at words 3 and 4) and
;; GetAddrInfo(the node's, the service's and the hints' lengths, the answers' room; each in a static buffer
;; from word 5) [AZAHAR]: offline, a node written as numbers alone
(defun soc-dotted (at n)
  "the IPv4 address written as numbers in the N bytes at AT (a NUL ends it) -> T with *SOC-ADDR* set"
  (declare (type u32 at n))
  (let ((v 0) (part 0) (parts 0) (digits 0) (ok t) (done nil))
    (declare (type u32 v part parts digits))
    (dotimes (i (+ n 1))
      (unless done
        (let ((c (if (< i n) (rd8 (+ at i)) 0)))
          (declare (type u32 c))
          (cond ((and (>= c 48) (<= c 57) (< digits 3)) (setq part (+ (* part 10) (- c 48)) digits (+ digits 1)))
                ((and (or (= c 46) (= c 0)) (> digits 0) (<= part 255) (< parts 4))
                 (setq v (logior (ash v 8) part) parts (+ parts 1) part 0 digits 0)
                 (when (= c 0) (setq done t)))
                (t (setq ok nil done t))))))
    (when (and ok (= parts 4)) (setq *soc-addr* v))
    (and ok (= parts 4))))

(defun soc-host-by-name ()
  (let* ((len (min (in 1) (ash (in 3) -14))) (name (in 4)) (ok (soc-dotted name (min len 255))) (e *soc-scratch*))
    (declare (type u32 len name e))
    (when (and (not ok) (first-time-p #x5D000001))
      (say 1 "ctr: soc:U: GetHostByName of a name: the console is offline, a name resolves to nothing (once)"))
    (soc-reply 2 2 0)
    (out 2 (if ok 0 (soc-error-of 305)))
    (if ok
        (let ((h (stage-alloc #x1A88)))
          (declare (type u32 h))
          (guest-zero h #x1A88)
          (wr16 h 2) (wr16 (+ h 2) 4) (wr16 (+ h 4) 1)
          (guest-move (+ h 8) name (min len 255))
          (dotimes (k 4) (wr8 (+ h #x1908 k) (ldb (byte 8 (- 24 (* 8 k))) *soc-addr*)))
          (soc-static-out 0 h #x1A88 3)
          (setq *stage-top* h))
        (soc-static-out 0 e 0 3)))
  nil)

(defun soc-addr-info ()
  (let* ((node-len (in 1)) (hints (in 3)) (passive (and (> hints 0) (logbitp 0 (rd32 (in 10)))))
         ;; no node: the address to bind with AI_PASSIVE (0.0.0.0), else the loopback's
         (ok (if (= node-len 0)
                 (progn (setq *soc-addr* (if passive 0 +loopnet-loopback+)) t)
                 (soc-dotted (in 6) (min node-len 255))))
         (port 0) (room (floor (in 4) #x130)) (type 0))
    (declare (type u32 node-len hints port room type))
    ;; the service, a port written as numbers
    (when (> (in 2) 0)
      (dotimes (i (min (in 2) 5))
        (let ((c (rd8 (+ (in 8) i)))) (when (and (>= c 48) (<= c 57)) (setq port (+ (* port 10) (- c 48)))))))
    (when (> hints 0) (setq type (rd32 (+ (in 10) 8))))
    (when (and (not ok) (first-time-p #x5D000002))
      (say 1 "ctr: soc:U: GetAddrInfo of a name: the console is offline, a name resolves to nothing (once)"))
    (soc-reply 3 2 0)
    (out 2 (if ok 0 (soc-error-of 305)))
    (out 3 (if ok 1 0))
    (if (and ok (> room 0))
        (let ((a (stage-alloc #x130)))
          (declare (type u32 a))
          (guest-zero a #x130)
          (wr32 (+ a 4) 2)
          (wr32 (+ a 8) (if (= type 0) 1 type))
          (wr32 (+ a 12) (if (= type 2) 17 6))
          (wr32 (+ a 16) 8)
          (soc-addr-put (+ a #x114) *soc-addr* port)
          (soc-static-out 0 a #x130 4)
          (setq *stage-top* a))
        (soc-static-out 0 *soc-scratch* 0 4)))
  nil)

;;; ---- the dispatch --------------------------------------------------------------------------------

(defun soc-run ()
  "the request in *CB*: answered, or its thread parked; the threads a change could free ask again"
  (let ((before *net-changes*))
    (declare (type u32 before))
    (setq *soc-calls* (+ *soc-calls* 1))
    (case *ipc-cmd*
      (#x01 (soc-reply 1 0 (if (= *soc-started* 1) +soc-started+ 0)) (setq *soc-started* 1))
      (#x02 (soc-open))
      (#x03 (let ((s (soc-socket (in 1)))) (declare (type u32 s))
              (unless (= s 32) (soc-answer (soc-value (net-listen s (in 2)))))))
      (#x04 (soc-accept))
      (#x05 (soc-bind-or-connect 0))
      (#x06 (soc-bind-or-connect 1))
      (#x07 (soc-recv 1))
      (#x08 (soc-recv 0))
      (#x09 (soc-send 1))
      (#x0A (soc-send 0))
      (#x0B (soc-close))
      (#x0C (soc-shutdown))
      (#x0D (soc-host-by-name))
      (#x0E (soc-reply 2 2 0) (out 2 (soc-error-of 305)) (soc-static-out 0 *soc-scratch* 0 3)) ; GetHostByAddr: offline
      (#x0F (soc-addr-info))
      (#x10 (soc-reply 2 4 0) (out 2 (soc-error-of 305))                                       ; GetNameInfo: offline
            (soc-static-out 0 *soc-scratch* 0 3) (soc-static-out 1 *soc-scratch* 0 5))
      (#x11 (soc-getsockopt))
      (#x12 (soc-setsockopt))
      (#x13 (soc-fcntl))
      (#x14 (soc-poll))
      (#x16 (soc-reply 2 0 0) (out 2 0))         ; GetHostId: offline, no address of its own
      (#x17 (soc-name 0))
      (#x18 (soc-name 1))
      (#x19 (soc-reply 1 0 (if (= *soc-started* 1) 0 +soc-not-started+)) (soc-close-all) (setq *soc-started* 0))
      (#x21 (soc-close-all) (soc-reply 1 0 0))   ; CloseSockets: the process's
      (t (ipc-unknown (iface-of "xspe::ctr::soc") *ipc-cmd*)))
    (unless (= before *net-changes*) (ipc-wake-parked)))
  nil)

(defun ipc-soc () (soc-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x02 #x03 #x04 #x05 #x06 #x07 #x08 #x09 #x0A #x0B #x0C #x0D #x0E #x0F #x10 #x11 #x12 #x13 #x14
               #x16 #x17 #x18 #x19 #x21))
    (ctr-body-add "xspe::ctr::soc" c 'ipc-soc)))
