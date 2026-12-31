;; bsd:u and bsd:s (src/os/horizon/service/bsd.lisp) through sm, on the
;; network state's loop backend: the registration, the sockets and their
;; refusals, bind and the names, the timeouts, the options, fcntl and ioctl,
;; the commands that send and receive, a stream on the loopback, Poll and
;; Select, and the waits. Each "ok" line checks a value against the one
;; ScarletNX's tests/bsd_service.c (at 6954af42) takes from its bsd, or
;; against what ScarletNX answers with its network option off, or against
;; Linux's answer to the same calls (docs/refs.md [LINUXSOCK]).
(in-package :os.horizon.ipc)

(defun bsd (h what cmd raw &rest keys)
  "a socket command -> (ret errno), the ret signed"
  (apply #'request 4 cmd raw keys)
  (ask h what 3)
  (list (sext 32 (reply32 0)) (reply32 1)))
;; a buffer in (0x21, AutoSelect) comes as an A descriptor and an empty X one, as the SDK sends a large one
(defun buf-fill (a n b) (dotimes (i n) (ww8 (+ a i) b)))
(defun sockaddr (a family port-be b0 b1 b2 b3)
  "the guest's sockaddr_in at A: FreeBSD's layout"
  (buf-fill a 16 0)
  (ww8 a 16) (ww8 (+ a 1) family) (ww8 (+ a 2) (ldb (byte 8 8) port-be)) (ww8 (+ a 3) (ldb (byte 8 0) port-be))
  (ww8 (+ a 4) b0) (ww8 (+ a 5) b1) (ww8 (+ a 6) b2) (ww8 (+ a 7) b3))
(defun timeval (a sec usec) (ww64 a (ldb (byte 64 0) sec)) (ww64 (+ a 8) (ldb (byte 64 0) usec)))
(defconstant +in+ (+ +buf+ #x1000))
(defconstant +out+ (+ +buf+ #x2000))

(boot)
(defparameter *bsd* (open-service "bsd:u"))

(format t "~%---- the registration~%")
(request 4 0 '(0 0 0 0 0 0 0 0 0 0 #x10000 0) :pid t :copy (list #x77))
(ask *bsd* "RegisterClient" 1)
(check "errno 0" (reply32 0) 0)
(request 4 36 '(0 0 #x1000c 0) :pid t)
(ask *bsd* "RegisterClientOunce" 1)
(check "errno 0" (reply32 0) 0)

(format t "~%---- the sockets~%")
(defparameter *l* (first (bsd *bsd* "Socket(AF_INET, SOCK_STREAM)" 2 '(2 1 0))))
(check "descriptor 0, the lowest free" *l* 0)
(check "bsd:u has no raw TCP sockets: EINVAL" (bsd *bsd* "Socket(AF_INET, SOCK_RAW, TCP)" 2 '(2 3 6)) '(-1 22))
(check "nor raw sockets of protocol 0 (Amberlith's bsd-local): EINVAL" (bsd *bsd* "Socket(AF_INET, SOCK_RAW, 0)" 2 '(2 3 0))
       '(-1 22))
(check "nor seqpacket sockets: EINVAL" (bsd *bsd* "Socket(AF_INET, SOCK_SEQPACKET)" 2 '(2 5 0)) '(-1 22))
(check "raw ICMP is allowed (Eden)" (bsd *bsd* "Socket(AF_INET, SOCK_RAW, ICMP)" 2 '(2 3 1)) '(1 0))
(check "an unknown family: EAFNOSUPPORT" (bsd *bsd* "Socket(AF_UNIX, SOCK_STREAM)" 2 '(1 1 0)) '(-1 97))
(check "UDP on a stream: EPROTONOSUPPORT" (bsd *bsd* "Socket(AF_INET, SOCK_STREAM, UDP)" 2 '(2 1 17)) '(-1 93))
(defparameter *c* (first (bsd *bsd* "Socket(AF_INET, SOCK_STREAM | SOCK_NONBLOCK)" 2 (list 2 (logior 1 #x20000000) 0))))
(check "after the others" (> *c* *l*) t)
(check "Fcntl F_GETFL: O_NONBLOCK as the SDK reads it" (logand (first (bsd *bsd* "Fcntl F_GETFL" 20 (list *c* 3 0))) #x800) #x800)
(check "Fcntl F_SETFL 0, then F_GETFL" (progn (bsd *bsd* "Fcntl F_SETFL" 20 (list *c* 4 0))
                                              (bsd *bsd* "Fcntl F_GETFL" 20 (list *c* 3 0)))
       '(0 0))
(check "Fcntl of another command: EINVAL" (bsd *bsd* "Fcntl 99" 20 (list *c* 99 0)) '(-1 22))

(format t "~%---- bind and the names~%")
(sockaddr +in+ 2 0 127 0 0 1)
(check "Bind to 127.0.0.1, port 0" (bsd *bsd* "Bind" 13 (list *l*) :a (list (list +in+ 16)) :x (list (list 0 0 0))) '(0 0))
(check "a second Bind: EINVAL" (bsd *bsd* "Bind again" 13 (list *l*) :a (list (list +in+ 16)) :x (list (list 0 0 0))) '(-1 22))
(buf-fill +out+ 32 #xEE)
(check "GetSockName: 16 bytes" (bsd *bsd* "GetSockName" 16 (list *l*) :b (list (list +out+ 16))) '(0 0))
(check "the length 16" (reply32 2) 16)
(check "16, AF_INET, a port of the kit's (49152), 127.0.0.1"
       (loop for i below 8 collect (wr8 (+ +out+ i))) '(16 2 #xC0 0 127 0 0 1))
(buf-fill +out+ 32 #xEE)
(check "GetSockName into 8 bytes" (bsd *bsd* "GetSockName, 8 bytes" 16 (list *l*) :b (list (list +out+ 8))) '(0 0))
(check "the address cut, and the length cut: 8, the byte after it as it was"
       (list (reply32 2) (wr8 (+ +out+ 4)) (wr8 (+ +out+ 8))) '(8 127 #xEE))
(check "GetPeerName with no peer: ENOTCONN" (bsd *bsd* "GetPeerName" 15 (list *l*) :b (list (list +out+ 16))) '(-1 107))
(sockaddr +in+ 2 0 8 8 8 8)
(check "Bind to an address the console does not have: EADDRNOTAVAIL"
       (bsd *bsd* "Bind 8.8.8.8" 13 (list *c*) :a (list (list +in+ 16)) :x (list (list 0 0 0))) '(-1 99))
(check "Bind with 4 bytes: EINVAL" (bsd *bsd* "Bind, 4 bytes" 13 (list *c*) :a (list (list +in+ 4)) :x (list (list 0 0 0))) '(-1 22))
(check "Listen" (bsd *bsd* "Listen" 18 (list *l* 4)) '(0 0))
(check "SO_ACCEPTCONN reads 1"
       (progn (bsd *bsd* "GetSockOpt SO_ACCEPTCONN" 17 (list *l* #xFFFF 2) :b (list (list +out+ 4))) (wr32 +out+)) 1)
(defun ioctl (what fd req in out)
  "Ioctl REQ on FD, the first in buffer IN and the first out buffer OUT ((address size) or nil): the four of
   each that the interface declares"
  (bsd *bsd* what 19 (list fd req 1)
       :a (cons (or in (list 0 0)) (loop repeat 3 collect (list 0 0)))
       :x (loop for i below 4 collect (list 0 0 i))
       :b (cons (or out (list 0 0)) (loop repeat 3 collect (list 0 0)))))
(ww32 +in+ 1)
(check "Ioctl FIONBIO 1: the listener does not block"
       (ioctl "Ioctl FIONBIO" *l* #x8004667E (list +in+ 4) nil) '(0 0))
(check "Ioctl FIONBIO with 2 bytes: EFAULT"
       (ioctl "Ioctl FIONBIO, 2 bytes" *l* #x8004667E (list +in+ 2) nil) '(-1 14))
(check "Ioctl of another request: EINVAL" (ioctl "Ioctl 0x1234" *l* #x1234 nil nil) '(-1 22))
(check "Accept: no client comes, EAGAIN" (bsd *bsd* "Accept" 12 (list *l*) :b (list (list +out+ 16))) '(-1 11))

(format t "~%---- the timeouts and the options~%")
(defparameter *u* (first (bsd *bsd* "Socket(AF_INET, SOCK_DGRAM)" 2 '(2 2 0))))
(timeval +in+ 0 250000)
(check "SO_RCVTIMEO {0, 250000}" (bsd *bsd* "SetSockOpt SO_RCVTIMEO" 21 (list *u* #xFFFF #x1006) :a (list (list +in+ 16)) :x (list (list 0 0 0)))
       '(0 0))
(buf-fill +out+ 32 #xEE)
(bsd *bsd* "GetSockOpt SO_RCVTIMEO" 17 (list *u* #xFFFF #x1006) :b (list (list +out+ 16)))
(check "read back, a timeval of 16 bytes" (list (reply32 2) (wr64 +out+) (wr64 (+ +out+ 8))) '(16 0 250000))
(timeval +in+ 0 1000000)
(check "a tv_usec of a second: EDOM, as a BSD stack answers"
       (bsd *bsd* "SetSockOpt SO_RCVTIMEO {0, 1000000}" 21 (list *u* #xFFFF #x1006) :a (list (list +in+ 16)) :x (list (list 0 0 0))) '(-1 33))
(timeval +in+ -1 0)
(check "a tv_sec before zero: EDOM"
       (bsd *bsd* "SetSockOpt SO_SNDTIMEO {-1, 0}" 21 (list *u* #xFFFF #x1005) :a (list (list +in+ 16)) :x (list (list 0 0 0))) '(-1 33))
(ww32 +in+ 1)
(check "a timeout shorter than a timeval: EINVAL"
       (bsd *bsd* "SetSockOpt SO_RCVTIMEO, 4 bytes" 21 (list *u* #xFFFF #x1006) :a (list (list +in+ 4)) :x (list (list 0 0 0))) '(-1 22))
(check "SO_REUSEADDR" (bsd *bsd* "SetSockOpt SO_REUSEADDR" 21 (list *u* #xFFFF 4) :a (list (list +in+ 4)) :x (list (list 0 0 0))) '(0 0))
(check "Horizon's SO_NN_SHUTDOWN_EXEMPT: accepted"
       (bsd *bsd* "SetSockOpt SO_NN_SHUTDOWN_EXEMPT" 21 (list *u* #xFFFF #x10000) :a (list (list +in+ 4)) :x (list (list 0 0 0))) '(0 0))
(check "an int option of 2 bytes: EINVAL"
       (bsd *bsd* "SetSockOpt SO_BROADCAST, 2 bytes" 21 (list *u* #xFFFF #x20) :a (list (list +in+ 2)) :x (list (list 0 0 0))) '(-1 22))
(check "SO_TYPE: SOCK_DGRAM"
       (progn (bsd *bsd* "GetSockOpt SO_TYPE" 17 (list *u* #xFFFF #x1008) :b (list (list +out+ 4))) (wr32 +out+)) 2)
(check "SO_ERROR: 0"
       (progn (bsd *bsd* "GetSockOpt SO_ERROR" 17 (list *u* #xFFFF #x1007) :b (list (list +out+ 4))) (wr32 +out+)) 0)
(check "an option Horizon does not have: ENOPROTOOPT"
       (bsd *bsd* "GetSockOpt 0x7777" 17 (list *u* #xFFFF #x7777) :b (list (list +out+ 4))) '(-1 92))

(format t "~%---- what goes out and comes in~%")
(ww8 +in+ 7)
(check "Send with no peer: EDESTADDRREQ" (bsd *bsd* "Send" 10 (list *u* 0) :a (list (list +in+ 1)) :x (list (list 0 0 0))) '(-1 89))
(sockaddr (+ +in+ #x100) 2 1234 8 8 8 8)
(check "SendTo off the console: ENETUNREACH"
       (bsd *bsd* "SendTo 8.8.8.8" 11 (list *u* 0) :a (list (list +in+ 1) (list (+ +in+ #x100) 16)) :x (list (list 0 0 0) (list 0 0 1))) '(-1 101))
(sockaddr (+ +in+ #x100) 2 1234 127 0 0 1)
(check "SendTo loopback: sent" (bsd *bsd* "SendTo 127.0.0.1" 11 (list *u* 0) :a (list (list +in+ 1) (list (+ +in+ #x100) 16)) :x (list (list 0 0 0) (list 0 0 1)))
       '(1 0))
(check "Recv with MSG_DONTWAIT: nothing came to its port, EAGAIN"
       (bsd *bsd* "Recv, MSG_DONTWAIT" 8 (list *u* #x80) :b (list (list +out+ 16))) '(-1 11))
(check "Connect a stream off the console: ENETUNREACH"
       (progn (sockaddr +in+ 2 1234 8 8 8 8) (bsd *bsd* "Connect 8.8.8.8" 14 (list *c*) :a (list (list +in+ 16)) :x (list (list 0 0 0)))) '(-1 101))
(check "Recv on a stream not connected: ENOTCONN" (bsd *bsd* "Recv, stream" 8 (list *c* 0) :b (list (list +out+ 16)))
       '(-1 107))
(check "Close" (bsd *bsd* "Close" 26 (list *c*)) '(0 0))
(check "Close again: EBADF" (bsd *bsd* "Close again" 26 (list *c*)) '(-1 9))
(check "DuplicateSocket on bsd:u: EINVAL" (bsd *bsd* "DuplicateSocket" 27 (list *u* 0 0 0)) '(-1 22))
(check "a command bsd does not have: -1, EOPNOTSUPP" (bsd *bsd* "command 99" 99 '()) '(-1 95))

(format t "~%---- a stream on the loopback~%")
(sockaddr +in+ 2 0 127 0 0 1)
(bsd *bsd* "GetSockName of the listener" 16 (list *l*) :b (list (list +out+ 16)))
(defparameter *port* (logior (ash (wr8 (+ +out+ 2)) 8) (wr8 (+ +out+ 3))))
(defparameter *k* (first (bsd *bsd* "Socket(AF_INET, SOCK_STREAM)" 2 '(2 1 0))))
(sockaddr +in+ 2 *port* 127 0 0 1)
(check "Connect to the listener" (bsd *bsd* "Connect" 14 (list *k*) :a (list (list +in+ 16)) :x (list (list 0 0 0))) '(0 0))
(buf-fill +out+ 32 #xEE)
(defparameter *a* (bsd *bsd* "Accept" 12 (list *l*) :b (list (list +out+ 16))))
(check "Accept: a new descriptor, the peer's address of 16 bytes, 127.0.0.1"
       (list (> (first *a*) *k*) (second *a*) (reply32 2) (wr8 (+ +out+ 1)) (wr8 (+ +out+ 4))) '(t 0 16 2 127))
(setq *a* (first *a*))
(check "the accepted socket takes the listener's O_NONBLOCK (FreeBSD)"
       (logand (first (bsd *bsd* "Fcntl F_GETFL" 20 (list *a* 3 0))) #x800) #x800)
(dotimes (i 5) (ww8 (+ +in+ i) (char-code (char "hello" i))))
(check "Send 5 bytes" (bsd *bsd* "Send" 10 (list *k* 0) :a (list (list +in+ 5)) :x (list (list 0 0 0))) '(5 0))
(check "Ioctl FIONREAD: 5" (progn (ioctl "Ioctl FIONREAD" *a* #x4004667F nil (list +out+ 4))
                                  (wr32 +out+))
       5)
;; pollfds: fd, events, revents
(defun pollfd (a fd events) (ww32 a (ldb (byte 32 0) fd)) (ww32 (+ a 4) events))
(pollfd +in+ *a* #x41) (pollfd (+ +in+ 8) *k* #x4) (pollfd (+ +in+ 16) 77 1) (pollfd (+ +in+ 24) -1 1)
(buf-fill +out+ 32 #xEE)
(check "Poll: IN on the accepted end, OUT on the other, NVAL for 77 (counted), none for -1"
       (list (bsd *bsd* "Poll" 6 (list 4 0) :a (list (list +in+ 32)) :x (list (list 0 0 0)) :b (list (list +out+ 32)))
             (loop for i below 4 collect (ldb (byte 16 16) (wr32 (+ +out+ (* 8 i) 4)))))
       '((3 0) (#x41 4 #x20 0)))
(check "Poll of no entries: -1, errno 0 (Eden)" (bsd *bsd* "Poll, none" 6 (list 0 0) :a (list (list 0 0)) :x (list (list 0 0 0)) :b (list (list 0 0))) '(-1 0))
(buf-fill +in+ 32 0) (buf-fill +out+ 32 #xEE)
(ww8 +in+ (ash 1 *a*)) (ww8 (+ +in+ 8) (ash 1 *k*))
(defun select-raw (nfds sec usec null) (list nfds 0 (lo sec) (hi sec) (lo usec) (hi usec) null 0))
(check "Select: the accepted end readable, the other writable, 2 bits"
       (list (bsd *bsd* "Select" 5 (select-raw 8 0 0 0)
                  :a (list (list +in+ 1) (list (+ +in+ 8) 1) (list 0 0)) :x (list (list 0 0 0) (list 0 0 1) (list 0 0 2))
                  :b (list (list +out+ 1) (list (+ +out+ 8) 1) (list (+ +out+ 16) 1)))
             (wr8 +out+) (wr8 (+ +out+ 8)) (wr8 (+ +out+ 16)))
       (list '(2 0) (ash 1 *a*) (ash 1 *k*) 0))
(ww8 +in+ (ash 1 77))
(check "Select of a descriptor not open: EBADF"
       (bsd *bsd* "Select, 77" 5 (select-raw 78 0 0 0) :a (list (list +in+ 10) (list 0 0) (list 0 0))
            :x (list (list 0 0 0) (list 0 0 1) (list 0 0 2)) :b (list (list 0 0) (list 0 0) (list 0 0))) '(-1 9))
(buf-fill +out+ 16 0)
(check "Recv: the 5 bytes" (list (bsd *bsd* "Recv" 8 (list *a* 0) :b (list (list +out+ 16)))
                                 (map 'string #'code-char (loop for i below 5 collect (wr8 (+ +out+ i)))))
       '((5 0) "hello"))

(format t "~%---- the waits~%")
(defun cpu0 () (aref os.horizon.kernel:*k-cpu* 0))
(defun send-park (cmd raw &rest keys)
  "the request sent as thread 0's SVC, its reply not read -> the result word of the message"
  (apply #'request 4 cmd raw keys)
  (setf (isa.a64:a64-pc (cpu0)) #x10004)
  (ipc-request *bsd* +msg+ +msg-size+))
(defun parked () (list (= (aref sched::*thr-state* 0) sched::thread-waiting)
                       (= (aref sched::*thr-wait* 0) os.horizon.kernel:wait-request)
                       (isa.a64:a64-pc (cpu0))))
(defun deadline ()
  (let ((d (aref sched::*thr-deadline* 0))) (if (= d sched::no-deadline) :none (- d (sched::clock-now)))))
(send-park 8 (list *k* 0) :b (list (list +out+ 16)))
(check "Recv on a blocking stream with nothing there: the request parks with no deadline, the pc on the SVC"
       (list (parked) (deadline) os.horizon.service::*bsd-parked*) '((t t #x10000) :none 1))
(setq *thr-current* 1)
(ww8 +in+ 33)
(check "another thread sends 1 byte: thread 0 runs again"
       (list (bsd *bsd* "Send from thread 1" 10 (list *a* 0) :a (list (list +in+ 1)) :x (list (list 0 0 0)))
             (aref sched::*thr-state* 0) (isa.a64:a64-pc (cpu0)))
       (list '(1 0) sched::thread-ready #x10000))
(setq *thr-current* 0)
(check "the Recv again: the byte" (list (bsd *bsd* "Recv again" 8 (list *k* 0) :b (list (list +out+ 16))) (wr8 +out+))
       '((1 0) 33))
(timeval +in+ 0 1000)
(bsd *bsd* "SetSockOpt SO_RCVTIMEO {0, 1000}" 21 (list *k* #xFFFF #x1006) :a (list (list +in+ 16)) :x (list (list 0 0 0)))
(send-park 8 (list *k* 0) :b (list (list +out+ 16)))
(check "with SO_RCVTIMEO of 1 ms: parked for 1000 us" (list (parked) (deadline)) '((t t #x10000) 1000))
(sched::sched-expire (+ (sched::clock-now) 1000))
(check "its deadline passes: thread 0 runs again, late"
       (list (aref sched::*thr-state* 0) (aref os.horizon.kernel:*k-late* 0)) (list sched::thread-ready 1))
(check "the Recv again: EAGAIN, counted" (list (bsd *bsd* "Recv, late" 8 (list *k* 0) :b (list (list +out+ 16)))
                                               os.horizon.service::*bsd-late*)
       '((-1 11) 1))
(setf (aref os.horizon.kernel:*k-late* 0) 0)        ; os-call clears the mark when the SVC ends
(check "MSG_DONTWAIT on the blocking stream: EAGAIN, no park"
       (list (bsd *bsd* "Recv, MSG_DONTWAIT" 8 (list *k* #x80) :b (list (list +out+ 16))) os.horizon.service::*bsd-parked*)
       '((-1 11) 2))
(pollfd +in+ *k* 1)
(send-park 6 (list 1 5) :a (list (list +in+ 8)) :x (list (list 0 0 0)) :b (list (list +out+ 8)))
(check "Poll with nothing ready and 5 ms: parked for 5000 us" (list (parked) (deadline)) '((t t #x10000) 5000))
(sched::sched-expire (+ (sched::clock-now) 5000))
(check "the Poll again, late: 0" (bsd *bsd* "Poll, late" 6 (list 1 5) :a (list (list +in+ 8)) :x (list (list 0 0 0))
                                      :b (list (list +out+ 8)))
       '(0 0))
(setf (aref os.horizon.kernel:*k-late* 0) 0)
(check "Shutdown of the sending end, and the other end reads its end: 0"
       (list (bsd *bsd* "Shutdown SHUT_WR" 22 (list *a* 1)) (bsd *bsd* "Recv, the end" 8 (list *k* 0) :b (list (list +out+ 16))))
       '((0 0) (0 0)))
(check "Close the three" (list (bsd *bsd* "Close" 26 (list *a*)) (bsd *bsd* "Close" 26 (list *k*)) (bsd *bsd* "Close" 26 (list *l*)))
       '((0 0) (0 0) (0 0)))

(format t "~%---- bsd:s~%")
(defparameter *bsds* (open-service "bsd:s"))
(check "a raw socket of protocol 0" (bsd *bsds* "Socket(AF_INET, SOCK_RAW, 0)" 2 '(2 3 0)) '(0 0))
(check "its descriptors are its own: 0 again, and DuplicateSocket gives 1"
       (bsd *bsds* "DuplicateSocket" 27 '(0 0 0 0)) '(1 0))
(request 4 1 '(0 0) :pid t)
(check "StartMonitoring" (list (ask *bsd* "StartMonitoring" 0) os.horizon.service::*bsd-monitor-pid*) '(0 81))
(ww32 +in+ 1) (ww32 (+ +in+ 4) 1)
(check "Sysctl -> -1 / EOPNOTSUPP"
       (bsd *bsd* "Sysctl" 7 '() :a (list (list +in+ 8) (list 0 0)) :x (list (list 0 0 0) (list 0 0 1))
            :b (list (list +out+ 16)) :c (list (list 0 0)))
       '(-1 95))
;; EventFd(u64 initval, u32 flags): CMIF sorts raw args by alignment -> flags (u32) at 0, pad at 4, initval (u64) at 8
(check "EventFd unknown flags -> EINVAL"
       (bsd *bsd* "EventFd(0, bad flags)" 31 '(#x8 0 0 0))
       '(-1 22))
(let ((cf (first (bsd *bsd* "EventFd(0, NONBLOCK|CLOEXEC_NX)" 31 '(#x6 0 0 0)))))
  (check "EventFd NONBLOCK|CLOEXEC_NX returns valid fd" (>= cf 0) t)
  (check "EventFd NONBLOCK|CLOEXEC_NX reflected in F_GETFL" (bsd *bsd* "Fcntl F_GETFL" 20 (list cf 3 0)) '(#x800 0))
  (bsd *bsd* "Close efd cloexec" 26 (list cf)))
(let ((ef (first (bsd *bsd* "EventFd(3, NONBLOCK)" 31 '(4 0 3 0)))))
  (check "EventFd returns valid fd" (>= ef 0) t)
  (check "EventFd NONBLOCK reflected in F_GETFL" (bsd *bsd* "Fcntl F_GETFL" 20 (list ef 3 0)) '(#x800 0))
  (pollfd +in+ ef #x45)
  (check "EventFd Poll before Read: IN|OUT"
         (list (bsd *bsd* "Poll efd" 6 (list 1 0) :a (list (list +in+ 8)) :x (list (list 0 0 0)) :b (list (list +out+ 8)))
               (ldb (byte 16 16) (wr32 (+ +out+ 4))))
         '((1 0) #x45))
  (ww64 +in+ 4)
  (check "EventFd Write 4 -> 8"
         (bsd *bsd* "Write efd" 24 (list ef) :a (list (list +in+ 8)) :x (list (list 0 0 0)))
         '(8 0))
  (ww64 +in+ 0)
  (check "EventFd Write 0 -> 8 no-op"
         (bsd *bsd* "Write efd 0" 24 (list ef) :a (list (list +in+ 8)) :x (list (list 0 0 0)))
         '(8 0))
  (check "EventFd short Write -> EINVAL"
         (bsd *bsd* "Write efd short" 24 (list ef) :a (list (list +in+ 4)) :x (list (list 0 0 0)))
         '(-1 22))
  (ww64 +in+ #xFFFFFFFFFFFFFFFF)
  (check "EventFd Write UINT64_MAX -> EINVAL"
         (bsd *bsd* "Write efd max" 24 (list ef) :a (list (list +in+ 8)) :x (list (list 0 0 0)))
         '(-1 22))
  (check "EventFd Read -> 8, value 7"
         (list (bsd *bsd* "Read efd" 25 (list ef) :b (list (list +out+ 8))) (wr64 +out+))
         '((8 0) 7))
  (check "EventFd nonblock Read empty -> EAGAIN"
         (bsd *bsd* "Read efd empty" 25 (list ef) :b (list (list +out+ 8)))
         '(-1 11))
  (pollfd +in+ ef #x41)
  (check "EventFd Poll after drain: 0 ready for IN"
         (bsd *bsd* "Poll efd empty" 6 (list 1 0) :a (list (list +in+ 8)) :x (list (list 0 0 0)) :b (list (list +out+ 8)))
         '(0 0))
  (ww64 +in+ #xFFFFFFFFFFFFFFFE)
  (check "EventFd Write max -> 8"
         (bsd *bsd* "Write efd full" 24 (list ef) :a (list (list +in+ 8)) :x (list (list 0 0 0)))
         '(8 0))
  (ww64 +in+ 1)
  (check "EventFd nonblock overflow Write -> EAGAIN"
         (bsd *bsd* "Write efd overflow" 24 (list ef) :a (list (list +in+ 8)) :x (list (list 0 0 0)))
         '(-1 11))
  (buf-fill (+ +out+ 16) 16 #xEE)
  (check "EventFd RecvFrom leaves addr untouched (addrlen 0)"
         (list (bsd *bsd* "RecvFrom efd" 9 (list ef 0) :b (list (list +out+ 8) (list (+ +out+ 16) 16)))
               (reply32 2) (wr32 (+ +out+ 16)))
         '((8 0) 0 #xEEEEEEEE))
  (check "EventFd Close" (bsd *bsd* "Close efd" 26 (list ef)) '(0 0)))
(let ((se (first (bsd *bsd* "EventFd(2, SEMAPHORE|NONBLOCK)" 31 '(5 0 2 0)))))
  (check "EventFd semaphore Read 1 -> 1"
         (list (bsd *bsd* "Read sem 1" 25 (list se) :b (list (list +out+ 8))) (wr64 +out+))
         '((8 0) 1))
  (check "EventFd semaphore Read 2 -> 1"
         (list (bsd *bsd* "Read sem 2" 25 (list se) :b (list (list +out+ 8))) (wr64 +out+))
         '((8 0) 1))
  (check "EventFd semaphore Read 3 -> EAGAIN"
         (bsd *bsd* "Read sem 3" 25 (list se) :b (list (list +out+ 8)))
         '(-1 11))
  (bsd *bsd* "Close sem" 26 (list se)))
(let ((be (first (bsd *bsd* "EventFd(0, blocking)" 31 '(0 0 0 0)))))
  (send-park 25 (list be) :b (list (list +out+ 8)))
  (check "EventFd blocking Read empty parks" (list (parked) (deadline)) '((t t #x10000) :none))
  (setq *thr-current* 1)
  (ww64 +in+ 9)
  (check "EventFd Write from thread 1 wakes thread 0"
         (list (bsd *bsd* "Write efd t1" 24 (list be) :a (list (list +in+ 8)) :x (list (list 0 0 0)))
               (aref sched::*thr-state* 0))
         (list '(8 0) sched::thread-ready))
  (setq *thr-current* 0)
  (check "EventFd blocking Read resumes with 9"
         (list (bsd *bsd* "Read efd t0" 25 (list be) :b (list (list +out+ 8))) (wr64 +out+))
         '((8 0) 9))
  (ww64 +in+ #xFFFFFFFFFFFFFFFD)
  (bsd *bsd* "Write efd near-max" 24 (list be) :a (list (list +in+ 8)) :x (list (list 0 0 0)))
  (ww64 +in+ 5)
  (send-park 24 (list be) :a (list (list +in+ 8)) :x (list (list 0 0 0)))
  (check "EventFd blocking Write overflow parks" (list (parked) (deadline)) '((t t #x10000) :none))
  (setq *thr-current* 1)
  (check "EventFd Read from thread 1 wakes blocked writer"
         (list (bsd *bsd* "Read efd t1" 25 (list be) :b (list (list +out+ 8)))
               (aref sched::*thr-state* 0))
         (list '(8 0) sched::thread-ready))
  (setq *thr-current* 0)
  (ww64 +in+ 5)
  (check "EventFd blocking Write resumes -> 8"
         (bsd *bsd* "Write efd t0" 24 (list be) :a (list (list +in+ 8)) :x (list (list 0 0 0)))
         '(8 0))
  (bsd *bsd* "Close blocking efd" 26 (list be)))
(put-string +in+ "res" 4)
(check "RegisterResourceStatisticsName -> 0"
       (bsd *bsd* "RegisterResourceStatisticsName" 32 '(0 0) :pid t :a (list (list +in+ 4)) :x (list (list 0 0 0)))
       '(0 0))
(let ((slot (dotimes (i os.horizon.service::bsd-slots 0)
              (when (/= (aref os.horizon.service::*bsd-owner* i) 0)
                (return i)))))
  (check "bsd-send/bsd-recv null buf with size > 0 -> -EFAULT"
         (list (os.horizon.service::bsd-send slot 0 16 0 0 0)
               (os.horizon.service::bsd-recv slot 0 16 0 0 0))
         '(-14 -14)))
