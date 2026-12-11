;;;; sfdnsres.lisp - sfdnsres: the resolver behind the SDK's getaddrinfo and gethostbyname, on the network state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/network/dns.c and the texts
;;;; of src/common/network/abi/gai.inc ([SCARLETNX]), which are ported from
;;;; Eden (src/core/hle/service/sockets/sfdnsres.cpp, sockets_translate.cpp):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project, GPL-3.0-or-later
;;;; SPDX-FileCopyrightText: Copyright 2018 yuzu Emulator Project, GPL-2.0-or-later
;;;;
;;;; The interface is declared here (DEFIPC-COMMAND), as
;;;; ScarletNX's dns.swipc first declared it (src/sys/horizon/ipc/ifaces.lisp).
;;;;
;;;;   * The names: the network state's (src/lib/netdns.lisp). A dotted IPv4
;;;;     number (as inet_pton reads it) and `localhost' on each mode, another
;;;;     name from the host's resolver on `--net host', EAI_AGAIN on the
;;;;     other modes and for a blocked domain. IPv4 alone, as the console.
;;;;     With no host, getaddrinfo gives the any address (AI_PASSIVE) or
;;;;     127.0.0.1. GetHostByAddr: `localhost' for 127.0.0.0/8, the host's
;;;;     reverse lookup on `host', HOST_NOT_FOUND for another.
;;;;   * The hostent and the addrinfo list that the request's buffer gets are
;;;;     libnx's resolver.c layout, which Eden checked on the console: fields
;;;;     big-endian, but the address and the port, which the console passes
;;;;     through htonl once more. A field is written only when all of it
;;;;     fits, and the size counts it either way (dns.c's PUT).
;;;;   * getaddrinfo's list: the entries of each socket type that the hints
;;;;     allow, as glibc gives them, in ScarletNX's order: stream and TCP, raw
;;;;     (when no service is named), datagram and UDP last; one entry of each
;;;;     type for each address. The first entry has the name asked for as its
;;;;     canonical name when the hints ask for one (AI_CANONNAME). No host and
;;;;     no service: EAI_NONAME. A socket type over 3: EAI_SOCKTYPE.
;;;;   * A service is a port number. A service name ("http") needs the host's
;;;;     services database, which the kit does not read: EAI_SERVICE, or
;;;;     EAI_NONAME with AI_NUMERICSERV.
;;;;   * The errors: netdb's error is 0 for success and EAI_SERVICE, 2
;;;;     (TRY_AGAIN) for EAI_AGAIN, 1 (HOST_NOT_FOUND) for another; bsd's errno
;;;;     is EINVAL for EAI_SERVICE (Eden's mappings). The texts: the netdb ones
;;;;     of dns.c and the gai ones of gai.inc (bionic's).
;;;;   * A cancel handle is 1: a request ends before a cancel could come.
;;;;
;;;; Not ported: the Tracy zones and plots, the log of each name.

(in-package :sys.horizon.service)

(defconstant dns-addrinfo-magic #xBEEFCAFE)
(defconstant dns-netdb-host-not-found 1)
(defconstant dns-netdb-try-again 2)
(defconstant dns-eai-socktype 10)
(defconstant dns-ai-numericserv 8)                ; FreeBSD's AI_NUMERICSERV

(declaim (type (unsigned-byte 64) *dns-ea* *dns-cap* *dns-n*)
         (type (unsigned-byte 32) *dns-port* *dns-serv-n*))
(defparameter *dns-ea* 0)    ; the reply's buffer, its size, and the bytes put so far
(defparameter *dns-cap* 0)
(defparameter *dns-n* 0)
(defparameter *dns-port* 0)  ; the service read: its port, and its length (0: none)
(defparameter *dns-serv-n* 0)

;; the texts of netdb's errors (0 to 4), then of getaddrinfo's (0 to 14: bionic's, Eden's sockets_translate.cpp,
;; ScarletNX's abi/gai.inc), then the two unknown ones
(defconstant dns-text-gai 5)
(defconstant dns-text-unknown 20)
(define-net-bytes *dns-text*
  "Resolver Error 0 (no error)" "Unknown host" "Host name lookup failure" "Unknown server error"
  "No address associated with name"
  "Success" "Address family for hostname not supported" "Temporary failure in name resolution"
  "Invalid value for ai_flags" "Non-recoverable failure in name resolution" "ai_family not supported"
  "Memory allocation failure" "No address associated with hostname"
  "hostname nor servname provided, or not known" "servname not supported for ai_socktype"
  "ai_socktype not supported" "System error returned in errno" "Invalid value for hints"
  "Resolved protocol is unknown" "Argument buffer overflow"
  "Unknown resolver error" "Unknown error")

(defun dns-start (ea cap)
  (declare (type (unsigned-byte 64) ea cap))
  (setq *dns-ea* ea *dns-cap* (if (= ea 0) 0 cap) *dns-n* 0)
  nil)

(defun dns-put (n v)
  "the N bytes of V, big-endian, when they all fit"
  (declare (type (unsigned-byte 32) n) (type (unsigned-byte 64) v))
  (when (<= (+ *dns-n* n) *dns-cap*)
    (dotimes (i n) (ww8 (+ *dns-ea* *dns-n* i) (ldb (byte 8 (* 8 (- n 1 i))) v))))
  (setq *dns-n* (+ *dns-n* n))
  nil)

(defun dns-put-le (n v)
  "the N bytes of V, little-endian: a big-endian field passed through htonl once more"
  (declare (type (unsigned-byte 32) n) (type (unsigned-byte 64) v))
  (when (<= (+ *dns-n* n) *dns-cap*)
    (dotimes (i n) (ww8 (+ *dns-ea* *dns-n* i) (ldb (byte 8 (* 8 i)) v))))
  (setq *dns-n* (+ *dns-n* n))
  nil)

(defun dns-put-name ()
  "the name of the network state and its end"
  (when (<= (+ *dns-n* *net-name-len* 1) *dns-cap*)
    (dotimes (i *net-name-len*) (ww8 (+ *dns-ea* *dns-n* i) (aref *net-name* i)))
    (ww8 (+ *dns-ea* *dns-n* *net-name-len*) 0))
  (setq *dns-n* (+ *dns-n* *net-name-len* 1))
  nil)

(defun dns-size ()
  (min *dns-n* *dns-cap*))

(defun dns-read-name (ea size)
  "the text of the buffer at EA (SIZE bytes, up to its end) as the network state's name -> its length"
  (declare (type (unsigned-byte 64) ea size))
  (setq *net-name-len* 0)
  (unless (= ea 0)
    (dotimes (i (min size (- +net-name-max+ 1)))
      (let ((c (wr8 (+ ea i))))
        (declare (type (unsigned-byte 8) c))
        (when (= c 0) (return))
        (setf (aref *net-name* i) c)
        (setq *net-name-len* (+ i 1)))))
  *net-name-len*)

(defun dns-read-service (ea size)
  "the service at EA (SIZE bytes, up to its end, at most 255) into *DNS-PORT* and *DNS-SERV-N* -> 1 when it is a
   port number (or none), else 0"
  (declare (type (unsigned-byte 64) ea size))
  (let ((num 1) (v 0))
    (declare (type (unsigned-byte 32) num v))
    (setq *dns-port* 0 *dns-serv-n* 0)
    (unless (= ea 0)
      (dotimes (i (min size 255))
        (let ((c (wr8 (+ ea i))))
          (declare (type (unsigned-byte 8) c))
          (when (= c 0) (return))
          (if (and (>= c 48) (<= c 57) (< v 65536)) (setq v (+ (* v 10) (- c 48))) (setq num 0))
          (setq *dns-serv-n* (+ i 1)))))
    (if (and (= num 1) (< v 65536))
        (progn (setq *dns-port* v) 1)
        0)))

(defun dns-be32 (ea)
  "the big-endian u32 at EA"
  (declare (type (unsigned-byte 64) ea))
  (logior (ash (wr8 ea) 24) (ash (wr8 (+ ea 1)) 16) (ash (wr8 (+ ea 2)) 8) (wr8 (+ ea 3))))

(defun dns-netdb (gai)
  (declare (type (unsigned-byte 32) gai))
  (cond ((or (= gai 0) (= gai +eai-service+)) 0)
        ((= gai +eai-again+) dns-netdb-try-again)
        (t dns-netdb-host-not-found)))

(defun dns-errno (gai)
  (declare (type (unsigned-byte 32) gai))
  (if (= gai +eai-service+) bsd-einval 0))

(defun dns-host-by-name (name name-size hostent hostent-size)
  "GetHostByNameRequest's hostent in its buffer -> the getaddrinfo error; the size in *DNS-N*"
  (declare (type (unsigned-byte 64) name name-size hostent hostent-size))
  (dns-read-name name name-size)
  (dns-start hostent hostent-size)
  (let ((gai (net-resolve 0 0)))
    (declare (type (unsigned-byte 32) gai))
    (when (= gai 0)
      (dns-put-name)                       ; h_name: the name asked for
      (dns-put 4 0)                        ; no aliases
      (dns-put 2 bsd-af-inet)              ; h_addrtype
      (dns-put 2 4)                        ; h_length
      (dns-put 4 *net-naddr*)
      (dotimes (k *net-naddr*) (dns-put-le 4 (aref *net-addrs* k))))
    gai))

(defun dns-entries (socktype protocol canon)
  "one addrinfo entry of each address, with the canonical name in the first when CANON is 1"
  (declare (type (unsigned-byte 32) socktype protocol canon))
  (dotimes (k *net-naddr*)
    (dns-put 4 dns-addrinfo-magic)
    (dns-put 4 0)                          ; ai_flags
    (dns-put 4 bsd-af-inet)
    (dns-put 4 socktype)
    (dns-put 4 protocol)
    (dns-put 4 16)                         ; ai_addrlen
    (dns-put 2 bsd-af-inet)                ; sin_family
    (dns-put-le 2 *dns-port*)
    (dns-put-le 4 (aref *net-addrs* k))
    (dns-put 8 0)
    (if (and (= k 0) (= canon 1)) (dns-put-name) (dns-put 1 0)))
  nil)

(defun dns-addr-info (host host-size service service-size hints hints-size response response-size)
  "GetAddrInfoRequest's list in its buffer -> the getaddrinfo error; the size in *DNS-N*"
  (declare (type (unsigned-byte 64) host host-size service service-size hints hints-size response response-size))
  (let ((flags 0) (socktype 0) (proto 0) (numeric (dns-read-service service service-size)))
    (declare (type (unsigned-byte 32) flags socktype proto numeric))
    (when (and (/= hints 0) (>= hints-size 24) (= (dns-be32 hints) dns-addrinfo-magic))
      (setq flags (dns-be32 (+ hints 4)) socktype (dns-be32 (+ hints 12)) proto (dns-be32 (+ hints 16))))
    (dns-read-name host host-size)
    (dns-start response response-size)
    (let ((gai (cond ((and (= *net-name-len* 0) (= *dns-serv-n* 0)) +eai-noname+)
                     ((> socktype 3) dns-eai-socktype)
                     ((and (= socktype bsd-sock-raw) (> *dns-serv-n* 0)) +eai-service+)
                     (t (let ((g (net-resolve flags (if (= *dns-serv-n* 0) 0 1))))
                          (declare (type (unsigned-byte 32) g))
                          (cond ((/= g 0) g)
                                ((= numeric 1) 0)
                                ((/= (logand flags dns-ai-numericserv) 0) +eai-noname+)
                                (t +eai-service+))))))
          (canon (if (/= (logand flags +ai-canonname+) 0) 1 0)))
      (declare (type (unsigned-byte 32) gai canon))
      (when (= gai 0)
        (let ((n 0))
          (declare (type (unsigned-byte 32) n))
          (when (and (or (= socktype 0) (= socktype bsd-sock-stream)) (or (= proto 0) (= proto 6)))
            (dns-entries bsd-sock-stream 6 canon) (setq n (+ n 1)))
          (when (and (or (= socktype 0) (= socktype bsd-sock-raw)) (= proto 0) (= *dns-serv-n* 0))
            (dns-entries bsd-sock-raw 0 (if (= n 0) canon 0)) (setq n (+ n 1)))
          (when (and (or (= socktype 0) (= socktype bsd-sock-dgram)) (or (= proto 0) (= proto 17)))
            (dns-entries bsd-sock-dgram 17 (if (= n 0) canon 0)) (setq n (+ n 1)))
          (if (= n 0)
              (setq gai dns-eai-socktype)
              (dns-put 4 0))))             ; the list's end
      gai)))

(defun dns-host-by-addr (addr addr-size hostent hostent-size)
  "GetHostByAddrRequest's hostent (the name of an in_addr) in its buffer -> netdb's error; the size in *DNS-N*"
  (declare (type (unsigned-byte 64) addr addr-size hostent hostent-size))
  (dns-start hostent hostent-size)
  (if (or (= addr 0) (< addr-size 4))
      dns-netdb-host-not-found
      (let ((a4 (dns-be32 addr)))
        (declare (type (unsigned-byte 32) a4))
        (if (/= (net-rname a4) 0)
            dns-netdb-host-not-found
            (progn (dns-put-name)
                   (dns-put 4 0)
                   (dns-put 2 bsd-af-inet)
                   (dns-put 2 4)
                   (dns-put 4 1)
                   (dns-put-le 4 a4)
                   0)))))

(defun dns-text (k text text-size)
  "text K of *DNS-TEXT* into the buffer, cut to it with a NUL last"
  (declare (type (unsigned-byte 32) k) (type (unsigned-byte 64) text text-size))
  (let ((start 0))
    (declare (type (unsigned-byte 32) start))
    (dotimes (i k)
      (loop (if (= (aref *dns-text* start) 0) (return) (setq start (+ start 1))))
      (setq start (+ start 1)))
    (when (and (/= text 0) (> text-size 0))
      (let ((n 0))
        (declare (type (unsigned-byte 64) n))
        (loop (when (or (= (aref *dns-text* (+ start n)) 0) (>= (+ n 1) text-size)) (return))
              (ww8 (+ text n) (aref *dns-text* (+ start n)))
              (setq n (+ n 1)))
        (ww8 (+ text n) 0))))
  rc-ok)

(defipc-command "nn::socket::resolver::IResolver" 2 "GetHostByNameRequest"
  :args ((use-nsd-resolve b8) (cancel-handle u32) (pid pid))
  :buffers ((name #x5) (hostent #x6))
  :outs ((netdb-error u32) (bsd-errno u32) (size u32))
  (let ((gai (dns-host-by-name name name-size hostent hostent-size)))
    (declare (type (unsigned-byte 32) gai))
    (setq netdb-error (dns-netdb gai) bsd-errno (dns-errno gai) size (if (= gai 0) (dns-size) 0))
    rc-ok))

(defipc-command "nn::socket::resolver::IResolver" 3 "GetHostByAddrRequest"
  :args ((addr-len u32) (type u32) (cancel-handle u32) (pid pid))
  :buffers ((addr #x5) (hostent #x6))
  :outs ((netdb-error u32) (bsd-errno u32) (size u32))
  (setq netdb-error (dns-host-by-addr addr addr-size hostent hostent-size)
        size (if (= netdb-error 0) (dns-size) 0))
  rc-ok)

(defipc-command "nn::socket::resolver::IResolver" 4 "GetHostStringErrorRequest"
  :args ((error i32))
  :buffers ((text #x6))
  (dns-text (if (and (>= error 0) (<= error 4)) error dns-text-unknown) text text-size))

(defipc-command "nn::socket::resolver::IResolver" 5 "GetGaiStringErrorRequest"
  :args ((error i32))
  :buffers ((text #x6))
  (dns-text (if (and (>= error 0) (<= error 14)) (+ dns-text-gai error) (+ dns-text-unknown 1)) text text-size))

(defipc-command "nn::socket::resolver::IResolver" 6 "GetAddrInfoRequest"
  :args ((use-nsd-resolve b8) (cancel-handle u32) (pid pid))
  :buffers ((host #x5) (service #x5) (hints #x5) (response #x6))
  :outs ((bsd-errno u32) (gai-error i32) (size u32))
  (let ((gai (dns-addr-info host host-size service service-size hints hints-size response response-size)))
    (declare (type (unsigned-byte 32) gai))
    (setq gai-error gai bsd-errno (dns-errno gai) size (if (= gai 0) (dns-size) 0))
    rc-ok))

;; requests finish before a cancel could come
(defipc-command "nn::socket::resolver::IResolver" 8 "GetCancelHandleRequest"
  :args ((pid pid))
  :outs ((cancel-handle u32))
  (setq cancel-handle 1) rc-ok)

;; UNVERIFIED: synchronous DNS requests complete before cancel; options accepted
(defipc-command "nn::socket::resolver::IResolver" 9 "CancelRequest"
  :args ((cancel-handle u32) (pid pid))
  rc-ok)

(defipc-command "nn::socket::resolver::IResolver" 10 "GetHostByNameRequestWithOptions"
  :args ((use-nsd-resolve u32) (cancel-handle u32) (pid pid))
  :buffers ((name #x21) (hostent #x22) (options #x21))
  :outs ((size u32) (netdb-error u32) (bsd-errno u32))
  (let ((gai (dns-host-by-name name name-size hostent hostent-size)))
    (declare (type (unsigned-byte 32) gai))
    (setq netdb-error (dns-netdb gai) bsd-errno (dns-errno gai) size (if (= gai 0) (dns-size) 0))
    rc-ok))

(defipc-command "nn::socket::resolver::IResolver" 11 "GetHostByAddrRequestWithOptions"
  :args ((addr-len u32) (type u32) (unknown u32) (cancel-handle u32) (pid pid))
  :buffers ((addr #x21) (hostent #x22) (options #x21))
  :outs ((size u32) (netdb-error u32) (bsd-errno u32))
  (setq netdb-error (dns-host-by-addr addr addr-size hostent hostent-size)
        size (if (= netdb-error 0) (dns-size) 0))
  rc-ok)

(defipc-command "nn::socket::resolver::IResolver" 12 "GetAddrInfoRequestWithOptions"
  :args ((use-nsd-resolve u32) (cancel-handle u32) (pid pid))
  :buffers ((host #x5) (service #x5) (hints #x5) (options #x21) (response #x22))
  :outs ((size u32) (gai-error i32) (netdb-error u32) (bsd-errno u32))
  (let ((gai (dns-addr-info host host-size service service-size hints hints-size response response-size)))
    (declare (type (unsigned-byte 32) gai))
    (setq gai-error gai netdb-error (dns-netdb gai) bsd-errno (dns-errno gai)
          size (if (= gai 0) (dns-size) 0))
    rc-ok))

;; UNVERIFIED: option setter acknowledged with errno 0
(defipc-command "nn::socket::resolver::IResolver" 14 "ResolverSetOptionRequest"
  :args ((unknown u32) (pid pid))
  :buffers ((options #x5))
  :outs ((ret i32) (bsd-errno u32))
  (setq ret 0 bsd-errno 0) rc-ok)

;;; ---- promoted sfdnsres family commands [UNVERIFIED] --------------------------------------------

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

(defipc-command "nn::socket::resolver::IResolver" 0 "SetDnsAddressesPrivateRequest"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::socket::resolver::IResolver" 1 "GetDnsAddressPrivateRequest"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::socket::resolver::IResolver" 7 "GetNameInfoRequest"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x6) (buf2 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf1 buf1-size) (sysmisc-zero-buf buf2 buf2-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::socket::resolver::IResolver" 13 "GetNameInfoRequestWithOptions"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5) (buf1 #x6) (buf2 #x6) (buf3 #x21))
  :outs ((out-raw (bytes #xC 4)))
  (sysmisc-zero-buf buf1 buf1-size) (sysmisc-zero-buf buf2 buf2-size) (sysh-zero-out out-raw 12) rc-ok)

(defipc-command "nn::socket::resolver::IResolver" 15 "ResolverGetOptionRequest"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x6))
  :outs ((out-raw (bytes #xC 4)))
  (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 12) rc-ok)
