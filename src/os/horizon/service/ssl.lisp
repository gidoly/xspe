;;;; ssl.lisp - ssl and ssl:s: Horizon's TLS contexts, connections, and options.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/network/ssl.swipc and
;;;; ssl.c ([SCARLETNX]; commit c2057750) and src/nx/hle/result_codes.inc.
;;;;
;;;; The interfaces are declared here (DEFIPC-COMMAND), as
;;;; ScarletNX's ssl.swipc first declared them (src/os/horizon/ipc/ifaces.lisp): ISslService (`ssl') and
;;;; ISslServiceForSystem (`ssl:s') share the same context pool,
;;;; ISslContext, and ISslConnection.
;;;;
;;;;   * CreateContext (0) gives an ISslContext (up to 32 active contexts)
;;;;     with CrlImportDateCheck (1) initially 1 (libnx); GetContextCount
;;;;     (1) returns the live count. SetInterfaceVersion (5) and
;;;;     FlushSessionCache (6) are :stub and answer success.
;;;;   * GetCertificateBufSize (3) and GetCertificates (2): with no
;;;;     system archive, built-in CA certificates hold only the
;;;;     terminating entry {-1, -1, 0, 0} (0x18 bytes, count 0), or
;;;;     CertBufferTooSmall when the buffer is smaller.
;;;;   * ISslContext: SetOption/GetOption (CrlImportDateCheck),
;;;;     CreateConnection (up to 8 per context), GetConnectionCount,
;;;;     ImportServerPki (PEM/DER, validates format and non-empty
;;;;     input), ImportClientPki, and RegisterInternalPki (slot taken,
;;;;     single client PKI per context).
;;;;   * ISslConnection: SetSocketDescriptor validates the descriptor
;;;;     against bsd's open sockets and its peer (NoSocket, InvalidSocket,
;;;;     NoConnection, AlreadyInUse), SetHostName/GetHostName (up to 255
;;;;     bytes), VerifyOption (default PeerCa | HostName, 3), IoMode
;;;;     (default Blocking, 1), SessionCacheMode, RenegotiationMode
;;;;     (default Secure, 1), OptionType 0..3 (DoNotCloseSocket refused
;;;;     after SetSocketDescriptor), SetNextAlpnProto format validation,
;;;;     GetVerifyCertError, Pending, Poll, and GetCipherInfo.
;;;;   * TLS I/O (DoHandshake, DoHandshakeGetServerCert, Read, Write,
;;;;     Peek): xspe has no host TLS library yet, so after checking
;;;;     NoSocket each call refuses cleanly with NetworkDown (and logs
;;;;     once).
;;;;
;;;; Results: Switchbrew "Error codes" (module 123) and Ryujinx (MIT) /
;;;; ScarletNX result_codes.inc names.

(in-package :os.horizon.service)

;; Switchbrew module 123: desc << 9 | 123
(defconstant rc-ssl-insufficient-memory #xCC7B)          ; 123-102 InsufficientMemory
(defconstant rc-ssl-no-socket #xCE7B)                    ; 123-103 NoSocket
(defconstant rc-ssl-invalid-socket #xD47B)               ; 123-106 InvalidSocket
(defconstant rc-ssl-invalid-option #xFC7B)               ; 123-126 InvalidOption
(defconstant rc-ssl-cert-buffer-too-small #x1947B)       ; 123-202 CertBufferTooSmall
(defconstant rc-ssl-already-in-use #x1967B)              ; 123-203 AlreadyInUse
(defconstant rc-ssl-no-connection #x1A07B)               ; 123-208 NoConnection
(defconstant rc-ssl-network-down #x1A87B)                ; 123-212 NetworkDown
(defconstant rc-ssl-client-pki-already-registered #x1AE7B) ; 123-215 ClientPkiAlreadyRegistered
(defconstant rc-ssl-bad-certificate #x2667B)             ; 123-307 SslErrorBadCertificate

(defconstant ssl-ctx-max 32)
(defconstant ssl-ctx-conns 8)
(defconstant ssl-conn-max 64)
(defconstant ssl-host-max 255)
(defconstant ssl-host-stride 256)
(defconstant ssl-cert-info-size #x18)
(defconstant ssl-cipher-info-size #x48)

(defconstant ssl-verify-default 3)                       ; VerifyPeerCa | VerifyHostName
(defconstant ssl-io-blocking 1)
(defconstant ssl-io-nonblocking 2)
(defconstant ssl-opt-do-not-close 0)
(defconstant ssl-opt-count 4)
(defconstant ssl-ctx-crl-date-check 1)
(defconstant ssl-cert-pem 1)
(defconstant ssl-cert-der 2)
(defconstant ssl-internal-pki-device-cert 1)
(defconstant ssl-reneg-secure 1)
(defconstant ssl-alpn-no-support 0)

(declaim (type (simple-array (unsigned-byte 8) (32)) *ssl-ctx-used*)
         (type (simple-array (unsigned-byte 32) (32)) *ssl-ctx-conns* *ssl-ctx-crl-date*)
         (type (simple-array (unsigned-byte 64) (32)) *ssl-ctx-client-id* *ssl-ctx-last-id*)
         (type (simple-array (unsigned-byte 8) (64)) *ssl-conn-used* *ssl-conn-opts*)
         (type (simple-array (unsigned-byte 32) (64)) *ssl-conn-ctx* *ssl-conn-verify* *ssl-conn-io-mode*
               *ssl-conn-cache-mode* *ssl-conn-reneg* *ssl-conn-verify-err* *ssl-conn-host-len*
               *ssl-conn-io-timeout* *ssl-conn-priv-opt*)
         (type (simple-array (signed-byte 32) (64)) *ssl-conn-fd*)
         (type (simple-array (unsigned-byte 8) (16384)) *ssl-conn-host*)
         (type (unsigned-byte 32) *ssl-contexts* *ssl-said* *ssl-iface-version*))
(defparameter *ssl-ctx-used* (make-array 32 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ssl-ctx-conns* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ssl-ctx-crl-date* (make-array 32 :element-type '(unsigned-byte 32) :initial-element 1))
(defparameter *ssl-ctx-client-id* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ssl-ctx-last-id* (make-array 32 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *ssl-conn-used* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ssl-conn-opts* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ssl-conn-ctx* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ssl-conn-fd* (make-array 64 :element-type '(signed-byte 32) :initial-element -1))
(defparameter *ssl-conn-verify* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 3))
(defparameter *ssl-conn-io-mode* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 1))
(defparameter *ssl-conn-cache-mode* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ssl-conn-reneg* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 1))
(defparameter *ssl-conn-verify-err* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ssl-conn-host-len* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ssl-conn-io-timeout* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ssl-conn-priv-opt* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *ssl-conn-host* (make-array 16384 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ssl-contexts* 0)
(defparameter *ssl-said* 0)
(defparameter *ssl-iface-version* 0)

(defun ssl-reset ()
  "reset ssl and ssl:s state at boot (services-reset, hooks.lisp)"
  (dotimes (i ssl-ctx-max)
    (setf (aref *ssl-ctx-used* i) 0 (aref *ssl-ctx-conns* i) 0
          (aref *ssl-ctx-crl-date* i) 1 (aref *ssl-ctx-client-id* i) 0
          (aref *ssl-ctx-last-id* i) 0))
  (dotimes (i ssl-conn-max)
    (setf (aref *ssl-conn-used* i) 0 (aref *ssl-conn-fd* i) -1
          (aref *ssl-conn-opts* i) 0 (aref *ssl-conn-host-len* i) 0
          (aref *ssl-conn-io-timeout* i) 0 (aref *ssl-conn-priv-opt* i) 0
          (aref *ssl-conn-ctx* i) 0 (aref *ssl-conn-verify* i) ssl-verify-default
          (aref *ssl-conn-io-mode* i) ssl-io-blocking
          (aref *ssl-conn-cache-mode* i) 0 (aref *ssl-conn-reneg* i) ssl-reneg-secure
          (aref *ssl-conn-verify-err* i) 0))
  (setq *ssl-contexts* 0 *ssl-said* 0 *ssl-iface-version* 0)
  nil)

(defun ssl-obj-freed (o)
  "release context or connection slot when object O loses its last reference"
  (declare (type (unsigned-byte 32) o))
  (let ((iface (aref *obj-iface* o)) (slot (aref *obj-data* o)))
    (declare (type (unsigned-byte 32) iface slot))
    (cond ((or (= iface (iface-of "nn::ssl::sf::ISslContext"))
               (= iface (iface-of "nn::ssl::sf::ISslContextForSystem")))
           (when (and (< slot ssl-ctx-max) (/= (aref *ssl-ctx-used* slot) 0))
             (setf (aref *ssl-ctx-used* slot) 0)
             (when (> *ssl-contexts* 0) (setq *ssl-contexts* (- *ssl-contexts* 1)))))
          ((= iface (iface-of "nn::ssl::sf::ISslConnection"))
           (when (and (< slot ssl-conn-max) (/= (aref *ssl-conn-used* slot) 0))
             (let ((ctx (aref *ssl-conn-ctx* slot)))
               (declare (type (unsigned-byte 32) ctx))
               (when (and (< ctx ssl-ctx-max) (/= (aref *ssl-ctx-used* ctx) 0)
                          (> (aref *ssl-ctx-conns* ctx) 0))
                 (setf (aref *ssl-ctx-conns* ctx) (- (aref *ssl-ctx-conns* ctx) 1))))
             (setf (aref *ssl-conn-used* slot) 0 (aref *ssl-conn-fd* slot) -1)))))
  nil)

(defun ssl-say-once (bit)
  (declare (type (unsigned-byte 32) bit))
  (if (logbitp bit *ssl-said*) nil (progn (setq *ssl-said* (logior *ssl-said* (ash 1 bit))) t)))

(defun ssl-new-context (self &optional sys-p)
  "allocate an ISslContext/ISslContextForSystem owned by session SELF -> (obj + 1), or 0"
  (declare (type (unsigned-byte 32) self))
  (let ((s (dotimes (i ssl-ctx-max ssl-ctx-max) (when (= (aref *ssl-ctx-used* i) 0) (return i))))
        (iface (if sys-p
                   (iface-of "nn::ssl::sf::ISslContextForSystem")
                   (iface-of "nn::ssl::sf::ISslContext"))))
    (declare (type (unsigned-byte 32) s iface))
    (if (= s ssl-ctx-max)
        0
        (let ((o (obj-new iface (aref *obj-name* self))))
          (declare (type (unsigned-byte 32) o))
          (if (= o obj-max)
              0
              (progn
                (setf (aref *ssl-ctx-used* s) 1 (aref *ssl-ctx-conns* s) 0
                      (aref *ssl-ctx-crl-date* s) 1 (aref *ssl-ctx-client-id* s) 0
                      (aref *ssl-ctx-last-id* s) 0 (aref *obj-data* o) s)
                (setq *ssl-contexts* (+ *ssl-contexts* 1))
                (+ o 1)))))))

(defun ssl-write-certs (certificates certificates-size)
  "write the empty BuiltInCertificateInfo terminator {-1, -1, 0, 0} -> rc-ok or CertBufferTooSmall"
  (declare (type (unsigned-byte 64) certificates certificates-size))
  (if (or (= certificates 0) (< certificates-size ssl-cert-info-size))
      rc-ssl-cert-buffer-too-small
      (progn
        (ww32 certificates #xFFFFFFFF)
        (ww32 (+ certificates 4) #xFFFFFFFF)
        (ww64 (+ certificates 8) 0)
        (ww64 (+ certificates 16) 0)
        rc-ok)))

(defun ssl-new-connection (self ctx)
  "allocate an ISslConnection under context slot CTX -> (obj + 1), or 0"
  (declare (type (unsigned-byte 32) self ctx))
  (if (>= (aref *ssl-ctx-conns* ctx) ssl-ctx-conns)
      0
      (let ((s (dotimes (i ssl-conn-max ssl-conn-max) (when (= (aref *ssl-conn-used* i) 0) (return i)))))
        (declare (type (unsigned-byte 32) s))
        (if (= s ssl-conn-max)
            0
            (let ((o (obj-new (iface-of "nn::ssl::sf::ISslConnection") (aref *obj-name* self))))
              (declare (type (unsigned-byte 32) o))
              (if (= o obj-max)
                  0
                  (progn
                          (setf (aref *ssl-conn-used* s) 1
                                (aref *ssl-conn-ctx* s) ctx
                                (aref *ssl-conn-fd* s) -1
                                (aref *ssl-conn-verify* s) ssl-verify-default
                                (aref *ssl-conn-io-mode* s) ssl-io-blocking
                                (aref *ssl-conn-cache-mode* s) 0
                                (aref *ssl-conn-reneg* s) ssl-reneg-secure
                                (aref *ssl-conn-opts* s) 0
                                (aref *ssl-conn-verify-err* s) 0
                                (aref *ssl-conn-host-len* s) 0
                                (aref *ssl-conn-io-timeout* s) 0
                                (aref *ssl-conn-priv-opt* s) 0
                                (aref *obj-data* o) s)
                    (setf (aref *ssl-ctx-conns* ctx) (+ (aref *ssl-ctx-conns* ctx) 1))
                    (+ o 1))))))))

(defun ssl-set-host (s addr size)
  "store up to SSL-HOST-MAX non-NUL bytes from ADDR of SIZE into connection S"
  (declare (type (unsigned-byte 32) s) (type (unsigned-byte 64) addr size))
  (let ((n (if (or (= addr 0) (= size 0)) 0 (min size ssl-host-max)))
        (base (* s ssl-host-stride))
        (len 0))
    (declare (type (unsigned-byte 32) n base len))
    (dotimes (i n)
      (let ((b (wr8 (+ addr i))))
        (declare (type (unsigned-byte 8) b))
        (when (= b 0) (return))
        (setf (aref *ssl-conn-host* (+ base len)) b)
        (setq len (+ len 1))))
    (setf (aref *ssl-conn-host* (+ base len)) 0
          (aref *ssl-conn-host-len* s) len))
  nil)

(defun ssl-get-host (s addr size)
  "copy stored host name (NUL-terminated when SIZE > 0) to ADDR -> full length"
  (declare (type (unsigned-byte 32) s) (type (unsigned-byte 64) addr size))
  (let ((len (aref *ssl-conn-host-len* s)) (base (* s ssl-host-stride)))
    (declare (type (unsigned-byte 32) len base))
    (when (and (/= addr 0) (> size 0))
      (let ((k (min len (- size 1))))
        (declare (type (unsigned-byte 32) k))
        (dotimes (i k) (ww8 (+ addr i) (aref *ssl-conn-host* (+ base i))))
        (ww8 (+ addr k) 0)))
    len))

(defun ssl-alpn-valid-p (addr size)
  "T when ADDR of SIZE bytes holds valid length-prefixed ALPN protocol names"
  (declare (type (unsigned-byte 64) addr size))
  (if (or (= addr 0) (< size 2) (> size #xFFFFFFFF))
      nil
      (let ((at 0) (ok t))
        (declare (type (unsigned-byte 64) at))
        (loop while (< at size) do
          (let ((l (wr8 (+ addr at))))
            (declare (type (unsigned-byte 8) l))
            (when (or (= l 0) (> l (- size at 1)))
              (setq ok nil)
              (return))
            (setq at (+ at 1 l))))
        ok)))

(defun ssl-tls-refused (s)
  "check socket presence and refuse TLS record/handshake cleanly once"
  (declare (type (unsigned-byte 32) s))
  (if (= (aref *ssl-conn-fd* s) -1)
      rc-ssl-no-socket
      (progn
        (when (ssl-say-once 0)
          (ipc-say 1 "ssl: TLS handshake refused (no TLS backend in resolute)"))
        rc-ssl-network-down)))

(defipc-command "nn::ssl::sf::ISslService" 0 "CreateContext"
  :args ((ssl-version "nn::ssl::sf::SslVersion") (pid pid))
  :out-objects ((context "nn::ssl::sf::ISslContext"))
  (let ((c (ssl-new-context self)))
    (declare (type (unsigned-byte 32) c))
    (if (= c 0) rc-ssl-insufficient-memory (progn (setq context c) rc-ok))))

(defipc-command "nn::ssl::sf::ISslService" 1 "GetContextCount"
  :outs ((count u32))
  (setq count *ssl-contexts*) rc-ok)

(defipc-command "nn::ssl::sf::ISslService" 2 "GetCertificates"
  :buffers ((certificates #x6) (ids #x5 (bytes 4)))
  :outs ((count u32))
  (let ((r (ssl-write-certs certificates certificates-size)))
    (declare (type (unsigned-byte 32) r))
    (when (= r rc-ok) (setq count 0))
    r))

(defipc-command "nn::ssl::sf::ISslService" 3 "GetCertificateBufSize"
  :buffers ((ids #x5 (bytes 4)))
  :outs ((size u32))
  (setq size ssl-cert-info-size) rc-ok)

(defipc-command "nn::ssl::sf::ISslService" 5 "SetInterfaceVersion"
  :args ((version u32))
  (setq *ssl-iface-version* version) rc-ok)

(defipc-command "nn::ssl::sf::ISslService" 6 "FlushSessionCache"
  :args ((type u32))
  :buffers ((host #x5))
  :outs ((count u32))
  (setq count 0) rc-ok)
(defipc-command "nn::ssl::sf::ISslServiceForSystem" 0 "CreateContext"
  :args ((ssl-version "nn::ssl::sf::SslVersion") (pid pid))
  :out-objects ((context "nn::ssl::sf::ISslContext"))
  (let ((c (ssl-new-context self)))
    (declare (type (unsigned-byte 32) c))
    (if (= c 0) rc-ssl-insufficient-memory (progn (setq context c) rc-ok))))

(defipc-command "nn::ssl::sf::ISslServiceForSystem" 1 "GetContextCount"
  :outs ((count u32))
  (setq count *ssl-contexts*) rc-ok)

(defipc-command "nn::ssl::sf::ISslServiceForSystem" 2 "GetCertificates"
  :buffers ((certificates #x6) (ids #x5 (bytes 4)))
  :outs ((count u32))
  (let ((r (ssl-write-certs certificates certificates-size)))
    (declare (type (unsigned-byte 32) r))
    (when (= r rc-ok) (setq count 0))
    r))

(defipc-command "nn::ssl::sf::ISslServiceForSystem" 3 "GetCertificateBufSize"
  :buffers ((ids #x5 (bytes 4)))
  :outs ((size u32))
  (setq size ssl-cert-info-size) rc-ok)

(defipc-command "nn::ssl::sf::ISslServiceForSystem" 5 "SetInterfaceVersion"
  :args ((version u32))
  (setq *ssl-iface-version* version) rc-ok)

(defipc-command "nn::ssl::sf::ISslServiceForSystem" 6 "FlushSessionCache"
  :args ((type u32))
  :buffers ((host #x5))
  :outs ((count u32))
  (setq count 0) rc-ok)

(defipc-command "nn::ssl::sf::ISslContext" 0 "SetOption"
  :args ((option "nn::ssl::sf::ContextOption") (value i32))
  (let ((ctx (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) ctx))
    (if (/= option ssl-ctx-crl-date-check)
        rc-ssl-invalid-option
        (progn (setf (aref *ssl-ctx-crl-date* ctx) (wrap 32 value)) rc-ok))))

(defipc-command "nn::ssl::sf::ISslContext" 1 "GetOption"
  :args ((option "nn::ssl::sf::ContextOption"))
  :outs ((value i32))
  (let ((ctx (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) ctx))
    (if (/= option ssl-ctx-crl-date-check)
        rc-ssl-invalid-option
        (progn (setq value (sext 32 (aref *ssl-ctx-crl-date* ctx))) rc-ok))))

(defipc-command "nn::ssl::sf::ISslContext" 2 "CreateConnection"
  :out-objects ((connection "nn::ssl::sf::ISslConnection"))
  (let ((c (ssl-new-connection self (aref *obj-data* self))))
    (declare (type (unsigned-byte 32) c))
    (if (= c 0) rc-ssl-insufficient-memory (progn (setq connection c) rc-ok))))

(defipc-command "nn::ssl::sf::ISslContext" 3 "GetConnectionCount"
  :outs ((count u32))
  (setq count (aref *ssl-ctx-conns* (aref *obj-data* self)))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslContext" 4 "ImportServerPki"
  :args ((format "nn::ssl::sf::CertificateFormat"))
  :buffers ((certificates #x5))
  :outs ((id u64))
  (let ((ctx (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) ctx))
    (cond ((and (/= format ssl-cert-pem) (/= format ssl-cert-der)) rc-ssl-invalid-option)
          ((or (= certificates 0) (= certificates-size 0)) rc-ssl-bad-certificate)
          (t (let ((next (+ (aref *ssl-ctx-last-id* ctx) 1)))
               (declare (type (unsigned-byte 64) next))
               (setf (aref *ssl-ctx-last-id* ctx) next)
               (setq id next)
               rc-ok)))))

(defipc-command "nn::ssl::sf::ISslContext" 5 "ImportClientPki"
  :buffers ((pkcs12 #x5) (password #x5))
  :outs ((id u64))
  (let ((ctx (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) ctx))
    (cond ((/= (aref *ssl-ctx-client-id* ctx) 0) rc-ssl-client-pki-already-registered)
          ((or (= pkcs12 0) (= pkcs12-size 0)) rc-ssl-bad-certificate)
          (t (let ((next (+ (aref *ssl-ctx-last-id* ctx) 1)))
               (declare (type (unsigned-byte 64) next))
               (setf (aref *ssl-ctx-last-id* ctx) next
                     (aref *ssl-ctx-client-id* ctx) next)
               (setq id next)
               rc-ok)))))

(defipc-command "nn::ssl::sf::ISslContext" 8 "RegisterInternalPki"
  :args ((pki "nn::ssl::sf::InternalPki"))
  :outs ((id u64))
  (let ((ctx (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) ctx))
    (cond ((/= pki ssl-internal-pki-device-cert) rc-ssl-invalid-option)
          ((/= (aref *ssl-ctx-client-id* ctx) 0) rc-ssl-client-pki-already-registered)
          (t (let ((next (+ (aref *ssl-ctx-last-id* ctx) 1)))
               (declare (type (unsigned-byte 64) next))
               (setf (aref *ssl-ctx-last-id* ctx) next
                     (aref *ssl-ctx-client-id* ctx) next)
               (setq id next)
               rc-ok)))))

(defipc-command "nn::ssl::sf::ISslConnection" 0 "SetSocketDescriptor"
  :args ((fd i32))
  :outs ((out-fd i32))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (if (/= (aref *ssl-conn-fd* s) -1)
        rc-ssl-already-in-use
        (let ((sock (bsd-find-socket fd)))
          (declare (type (unsigned-byte 32) sock))
          (cond ((= sock +net-fail+) rc-ssl-invalid-socket)
                ((/= (net-peer-name sock) 0) rc-ssl-no-connection)
                (t (setf (aref *ssl-conn-fd* s) fd)
                   (setq out-fd (if (logbitp ssl-opt-do-not-close (aref *ssl-conn-opts* s)) -1 fd))
                   rc-ok))))))

(defipc-command "nn::ssl::sf::ISslConnection" 1 "SetHostName"
  :buffers ((name #x5))
  (ssl-set-host (aref *obj-data* self) name name-size) rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 2 "SetVerifyOption"
  :args ((option "nn::ssl::sf::VerifyOption"))
  (setf (aref *ssl-conn-verify* (aref *obj-data* self)) option) rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 3 "SetIoMode"
  :args ((mode "nn::ssl::sf::IoMode"))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (cond ((= (aref *ssl-conn-fd* s) -1) rc-ssl-no-socket)
          ((and (/= mode ssl-io-blocking) (/= mode ssl-io-nonblocking)) rc-ssl-invalid-option)
          (t (setf (aref *ssl-conn-io-mode* s) mode) rc-ok))))

(defipc-command "nn::ssl::sf::ISslConnection" 4 "GetSocketDescriptor"
  :outs ((fd i32))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (if (= (aref *ssl-conn-fd* s) -1)
        rc-ssl-no-socket
        (progn (setq fd (aref *ssl-conn-fd* s)) rc-ok))))

(defipc-command "nn::ssl::sf::ISslConnection" 5 "GetHostName"
  :buffers ((name #x6))
  :outs ((size u32))
  (setq size (ssl-get-host (aref *obj-data* self) name name-size)) rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 6 "GetVerifyOption"
  :outs ((option "nn::ssl::sf::VerifyOption"))
  (setq option (aref *ssl-conn-verify* (aref *obj-data* self))) rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 7 "GetIoMode"
  :outs ((mode "nn::ssl::sf::IoMode"))
  (setq mode (aref *ssl-conn-io-mode* (aref *obj-data* self))) rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 8 "DoHandshake"
  (ssl-tls-refused (aref *obj-data* self)))

(defipc-command "nn::ssl::sf::ISslConnection" 9 "DoHandshakeGetServerCert"
  :buffers ((certificates #x6))
  :outs ((size u32) (count u32))
  (ssl-tls-refused (aref *obj-data* self)))

(defipc-command "nn::ssl::sf::ISslConnection" 10 "Read"
  :buffers ((data #x6))
  :outs ((size u32))
  (ssl-tls-refused (aref *obj-data* self)))

(defipc-command "nn::ssl::sf::ISslConnection" 11 "Write"
  :buffers ((data #x5))
  :outs ((size u32))
  (ssl-tls-refused (aref *obj-data* self)))

(defipc-command "nn::ssl::sf::ISslConnection" 12 "Pending"
  :outs ((size i32))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (if (= (aref *ssl-conn-fd* s) -1) rc-ssl-no-socket (progn (setq size 0) rc-ok))))

(defipc-command "nn::ssl::sf::ISslConnection" 13 "Peek"
  :buffers ((data #x6))
  :outs ((size u32))
  (ssl-tls-refused (aref *obj-data* self)))

(defipc-command "nn::ssl::sf::ISslConnection" 14 "Poll"
  :args ((events "nn::ssl::sf::PollEvent") (timeout-ms u32))
  :outs ((revents "nn::ssl::sf::PollEvent"))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (if (= (aref *ssl-conn-fd* s) -1) rc-ssl-no-socket (progn (setq revents 0) rc-ok))))

(defipc-command "nn::ssl::sf::ISslConnection" 15 "GetVerifyCertError"
  (let* ((s (aref *obj-data* self)) (r (aref *ssl-conn-verify-err* s)))
    (declare (type (unsigned-byte 32) s r))
    (setf (aref *ssl-conn-verify-err* s) 0)
    r))

(defipc-command "nn::ssl::sf::ISslConnection" 16 "GetNeededServerCertBufferSize"
  :outs ((size u32))
  (setq size 0) rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 17 "SetSessionCacheMode"
  :args ((mode "nn::ssl::sf::SessionCacheMode"))
  (setf (aref *ssl-conn-cache-mode* (aref *obj-data* self)) mode) rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 18 "GetSessionCacheMode"
  :outs ((mode "nn::ssl::sf::SessionCacheMode"))
  (setq mode (aref *ssl-conn-cache-mode* (aref *obj-data* self))) rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 19 "FlushSessionCache"
  rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 20 "SetRenegotiationMode"
  :args ((mode "nn::ssl::sf::RenegotiationMode"))
  (setf (aref *ssl-conn-reneg* (aref *obj-data* self)) mode) rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 21 "GetRenegotiationMode"
  :outs ((mode "nn::ssl::sf::RenegotiationMode"))
  (setq mode (aref *ssl-conn-reneg* (aref *obj-data* self))) rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 22 "SetOption"
  :args ((value b8) (option "nn::ssl::sf::OptionType"))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (if (or (>= option ssl-opt-count)
            (and (= option ssl-opt-do-not-close) (/= (aref *ssl-conn-fd* s) -1)))
        rc-ssl-invalid-option
        (let ((m (ash 1 option)) (cur (aref *ssl-conn-opts* s)))
          (declare (type (unsigned-byte 8) m cur))
          (setf (aref *ssl-conn-opts* s) (if (/= value 0) (logior cur m) (logand cur (logxor m #xFF))))
          rc-ok))))

(defipc-command "nn::ssl::sf::ISslConnection" 23 "GetOption"
  :args ((option "nn::ssl::sf::OptionType"))
  :outs ((value b8))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (if (>= option ssl-opt-count)
        rc-ssl-invalid-option
        (progn (setq value (if (logbitp option (aref *ssl-conn-opts* s)) 1 0)) rc-ok))))

(defipc-command "nn::ssl::sf::ISslConnection" 25 "GetCipherInfo"
  :args ((version u32))
  :buffers ((info #x6))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (if (= (aref *ssl-conn-fd* s) -1)
        rc-ssl-no-socket
        (progn
          (when (/= info 0) (dotimes (i (min ssl-cipher-info-size info-size)) (ww8 (+ info i) 0)))
          rc-ok))))

(defipc-command "nn::ssl::sf::ISslConnection" 26 "SetNextAlpnProto"
  :buffers ((protocols #x5))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (cond ((= (aref *ssl-conn-fd* s) -1) rc-ssl-no-socket)
          ((not (ssl-alpn-valid-p protocols protocols-size)) rc-ssl-invalid-option)
          (t rc-ok))))

(defipc-command "nn::ssl::sf::ISslConnection" 27 "GetNextAlpnProto"
  :buffers ((protocol #x6))
  :outs ((state "nn::ssl::sf::AlpnProtoState") (size u32))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (if (= (aref *ssl-conn-fd* s) -1)
        rc-ssl-no-socket
        (progn (setq state ssl-alpn-no-support size 0) rc-ok))))

;;; ---- promoted ssl family commands [UNVERIFIED] --------------------------------------------

(declaim
  (type (unsigned-byte 32) *sh-ssl-sysobj-opt* *sh-ssl-timeout*)
  (type (unsigned-byte 64) *sh-ssl-core-mask*)
)

(defparameter *sh-ssl-core-mask* 0)
(defparameter *sh-ssl-sysobj-opt* 1)
(defparameter *sh-ssl-timeout* 0)

(defun ssl-extra-reset ()
  "reset ssl batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *sh-ssl-core-mask* 0 *sh-ssl-sysobj-opt* 1 *sh-ssl-timeout* 0)
  nil)

(defipc-interface "nn::ssl::sf::ISslContextForSystem" :prefix "ssl-ctxs" :fallback "stub_ok")

(defipc-command "nn::ssl::sf::ISslConnection" 24 "GetVerifyCertErrors"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 28 "SetDtlsSocketDescriptor"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 29 "GetDtlsHandshakeTimeout"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 30 "SetPrivateOption"
  :args ((in-raw (bytes #x8 8)))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (when (< s ssl-conn-max) (setf (aref *ssl-conn-priv-opt* s) (wr32 (+ in-raw 4)))))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 31 "SetSrtpCiphers"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 32 "GetSrtpCipher"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 33 "ExportKeyingMaterial"
  :buffers ((buf0 #x6) (buf1 #x5) (buf2 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 34 "SetIoTimeout"
  :args ((in-raw (bytes #x4 4)))
  (let ((s (aref *obj-data* self))
        (tmo (wr32 in-raw)))
    (declare (type (unsigned-byte 32) s tmo))
    (setq *sh-ssl-timeout* tmo)
    (when (< s ssl-conn-max) (setf (aref *ssl-conn-io-timeout* s) tmo)))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 35 "GetIoTimeout"
  :outs ((out-raw (bytes #x4 4)))
  (let ((s (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) s))
    (out-put out-raw 4 (if (< s ssl-conn-max) (aref *ssl-conn-io-timeout* s) *sh-ssl-timeout*)))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 36 "GetSessionTicket"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 37 "SetSessionTicket"
  :buffers ((buf0 #x5))
  rc-ok)

(defun ssl-ctx-next-id (ctx)
  "allocate next non-zero PKI/CRL certificate ID on context slot CTX"
  (declare (type (unsigned-byte 32) ctx))
  (let ((next (+ (aref *ssl-ctx-last-id* ctx) 1)))
    (declare (type (unsigned-byte 64) next))
    (setf (aref *ssl-ctx-last-id* ctx) next)
    next))

(defipc-command "nn::ssl::sf::ISslContext" 6 "RemoveServerPki"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslContext" 7 "RemoveClientPki"
  :args ((in-raw (bytes #x8 8)))
  (let ((ctx (aref *obj-data* self))
        (id (wr64 in-raw)))
    (declare (type (unsigned-byte 32) ctx) (type (unsigned-byte 64) id))
    (when (and (< ctx ssl-ctx-max) (/= id 0) (= (aref *ssl-ctx-client-id* ctx) id))
      (setf (aref *ssl-ctx-client-id* ctx) 0)))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslContext" 9 "AddPolicyOid"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslContext" 10 "ImportCrl"
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (let ((ctx (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) ctx))
    (if (or (= buf0 0) (= buf0-size 0))
        rc-ssl-bad-certificate
        (progn (out-put out-raw 8 (ssl-ctx-next-id ctx)) rc-ok))))

(defipc-command "nn::ssl::sf::ISslContext" 11 "RemoveCrl"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslContext" 12 "ImportClientCertKeyPki"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (let ((ctx (aref *obj-data* self))
        (fmt (wr32 in-raw)))
    (declare (type (unsigned-byte 32) ctx fmt))
    (cond ((and (/= fmt ssl-cert-pem) (/= fmt ssl-cert-der)) rc-ssl-invalid-option)
          ((/= (aref *ssl-ctx-client-id* ctx) 0) rc-ssl-client-pki-already-registered)
          ((or (= buf0 0) (= buf0-size 0) (= buf1 0) (= buf1-size 0)) rc-ssl-bad-certificate)
          (t (let ((next (ssl-ctx-next-id ctx)))
               (declare (type (unsigned-byte 64) next))
               (setf (aref *ssl-ctx-client-id* ctx) next)
               (out-put out-raw 8 next)
               rc-ok)))))

(defipc-command "nn::ssl::sf::ISslContext" 13 "GeneratePrivateKeyAndCert"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6) (buf1 #x6) (buf2 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ssl::sf::ISslContextForSystem" 0 "SetOption"
  :args ((in-raw (bytes #x8 8)))
  (let ((ctx (aref *obj-data* self))
        (opt (wr32 in-raw))
        (val (wr32 (+ in-raw 4))))
    (declare (type (unsigned-byte 32) ctx opt val))
    (if (/= opt ssl-ctx-crl-date-check)
        rc-ssl-invalid-option
        (progn (setf (aref *ssl-ctx-crl-date* ctx) val) rc-ok))))

(defipc-command "nn::ssl::sf::ISslContextForSystem" 1 "GetOption"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (let ((ctx (aref *obj-data* self))
        (opt (wr32 in-raw)))
    (declare (type (unsigned-byte 32) ctx opt))
    (if (/= opt ssl-ctx-crl-date-check)
        rc-ssl-invalid-option
        (progn (out-put out-raw 4 (aref *ssl-ctx-crl-date* ctx)) rc-ok))))

(defipc-command "nn::ssl::sf::ISslContextForSystem" 2 "CreateConnection"
  :out-objects ((out-obj0 "nn::ssl::sf::ISslConnection"))
  (let ((c (ssl-new-connection self (aref *obj-data* self))))
    (declare (type (unsigned-byte 32) c))
    (if (= c 0) rc-ssl-insufficient-memory (progn (setq out-obj0 c) rc-ok))))

(defipc-command "nn::ssl::sf::ISslContextForSystem" 3 "GetConnectionCount"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (aref *ssl-ctx-conns* (aref *obj-data* self))) rc-ok)

(defipc-command "nn::ssl::sf::ISslContextForSystem" 4 "ImportServerPki"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (let ((ctx (aref *obj-data* self))
        (fmt (wr32 in-raw)))
    (declare (type (unsigned-byte 32) ctx fmt))
    (cond ((and (/= fmt ssl-cert-pem) (/= fmt ssl-cert-der)) rc-ssl-invalid-option)
          ((or (= buf0 0) (= buf0-size 0)) rc-ssl-bad-certificate)
          (t (out-put out-raw 8 (ssl-ctx-next-id ctx)) rc-ok))))

(defipc-command "nn::ssl::sf::ISslContextForSystem" 5 "ImportClientPki"
  :buffers ((buf0 #x5) (buf1 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (let ((ctx (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) ctx))
    (cond ((/= (aref *ssl-ctx-client-id* ctx) 0) rc-ssl-client-pki-already-registered)
          ((or (= buf0 0) (= buf0-size 0)) rc-ssl-bad-certificate)
          (t (let ((next (ssl-ctx-next-id ctx)))
               (declare (type (unsigned-byte 64) next))
               (setf (aref *ssl-ctx-client-id* ctx) next)
               (out-put out-raw 8 next)
               rc-ok)))))

(defipc-command "nn::ssl::sf::ISslContextForSystem" 6 "RemoveServerPki"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslContextForSystem" 7 "RemoveClientPki"
  :args ((in-raw (bytes #x8 8)))
  (let ((ctx (aref *obj-data* self))
        (id (wr64 in-raw)))
    (declare (type (unsigned-byte 32) ctx) (type (unsigned-byte 64) id))
    (when (and (< ctx ssl-ctx-max) (/= id 0) (= (aref *ssl-ctx-client-id* ctx) id))
      (setf (aref *ssl-ctx-client-id* ctx) 0)))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslContextForSystem" 8 "RegisterInternalPki"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (let ((ctx (aref *obj-data* self))
        (pki (wr32 in-raw)))
    (declare (type (unsigned-byte 32) ctx pki))
    (cond ((/= pki ssl-internal-pki-device-cert) rc-ssl-invalid-option)
          ((/= (aref *ssl-ctx-client-id* ctx) 0) rc-ssl-client-pki-already-registered)
          (t (let ((next (ssl-ctx-next-id ctx)))
               (declare (type (unsigned-byte 64) next))
               (setf (aref *ssl-ctx-client-id* ctx) next)
               (out-put out-raw 8 next)
               rc-ok)))))

(defipc-command "nn::ssl::sf::ISslContextForSystem" 9 "AddPolicyOid"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslContextForSystem" 10 "ImportCrl"
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (let ((ctx (aref *obj-data* self)))
    (declare (type (unsigned-byte 32) ctx))
    (if (or (= buf0 0) (= buf0-size 0))
        rc-ssl-bad-certificate
        (progn (out-put out-raw 8 (ssl-ctx-next-id ctx)) rc-ok))))

(defipc-command "nn::ssl::sf::ISslContextForSystem" 11 "RemoveCrl"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslContextForSystem" 12 "ImportClientCertKeyPki"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (let ((ctx (aref *obj-data* self))
        (fmt (wr32 in-raw)))
    (declare (type (unsigned-byte 32) ctx fmt))
    (cond ((and (/= fmt ssl-cert-pem) (/= fmt ssl-cert-der)) rc-ssl-invalid-option)
          ((/= (aref *ssl-ctx-client-id* ctx) 0) rc-ssl-client-pki-already-registered)
          ((or (= buf0 0) (= buf0-size 0) (= buf1 0) (= buf1-size 0)) rc-ssl-bad-certificate)
          (t (let ((next (ssl-ctx-next-id ctx)))
               (declare (type (unsigned-byte 64) next))
               (setf (aref *ssl-ctx-client-id* ctx) next)
               (out-put out-raw 8 next)
               rc-ok)))))

(defipc-command "nn::ssl::sf::ISslContextForSystem" 13 "GeneratePrivateKeyAndCert"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6) (buf1 #x6) (buf2 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ssl::sf::ISslContextForSystem" 100 "CreateConnectionEx"
  :out-objects ((out-obj0 "nn::ssl::sf::ISslConnection"))
  (let ((c (ssl-new-connection self (aref *obj-data* self))))
    (declare (type (unsigned-byte 32) c))
    (if (= c 0) rc-ssl-insufficient-memory (progn (setq out-obj0 c) rc-ok))))

(defipc-command "nn::ssl::sf::ISslService" 4 "DebugIoctl"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ssl::sf::ISslService" 7 "SetDebugOption"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslService" 8 "GetDebugOption"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ssl::sf::ISslService" 9 "ClearTls12FallbackFlag"
  rc-ok)

(defipc-command "nn::ssl::sf::ISslService" 10 "GetCertificateByIndex"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6) (buf1 #x6))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::ssl::sf::ISslService" 11 "GetTrustedCertificateCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ssl::sf::ISslServiceForSystem" 4 "DebugIoctl"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ssl::sf::ISslServiceForSystem" 7 "SetDebugOption"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslServiceForSystem" 8 "GetDebugOption"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ssl::sf::ISslServiceForSystem" 9 "ClearTls12FallbackFlag"
  rc-ok)

(defipc-command "nn::ssl::sf::ISslServiceForSystem" 10 "GetCertificateByIndex"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6) (buf1 #x6))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::ssl::sf::ISslServiceForSystem" 11 "GetTrustedCertificateCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ssl::sf::ISslServiceForSystem" 100 "CreateContextForSystem"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::ssl::sf::ISslContextForSystem"))
  (let ((c (ssl-new-context self t)))
    (declare (type (unsigned-byte 32) c))
    (if (= c 0) rc-ssl-insufficient-memory (progn (setq out-obj0 c) rc-ok))))

(defipc-command "nn::ssl::sf::ISslServiceForSystem" 101 "SetThreadCoreMask"
  :args ((in-raw (bytes #x8 8)))
  (setq *sh-ssl-core-mask* (wr64 in-raw)) rc-ok)

(defipc-command "nn::ssl::sf::ISslServiceForSystem" 102 "GetThreadCoreMask"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sh-ssl-core-mask*) rc-ok)

(defipc-command "nn::ssl::sf::ISslServiceForSystem" 103 "VerifySignature"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5) (buf1 #x5) (buf2 #x5))
  rc-ok)
