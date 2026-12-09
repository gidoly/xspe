;;;; ssl.lisp - ssl and ssl:s: Horizon's TLS contexts, connections, and options.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/network/ssl.swipc and
;;;; ssl.c ([SCARLETNX]; commit c2057750) and src/nx/hle/result_codes.inc.
;;;;
;;;; The interfaces are ssl.swipc's (a copy of ScarletNX's, here;
;;;; src/sys/horizon/ipc/gen/ifaces.lisp): ISslService (`ssl') and
;;;; ISslServiceForSystem (`ssl:s') share the same context pool,
;;;; ISslContext, and ISslConnection.
;;;;
;;;;   * CreateContext (0) gives an ISslContext (up to 32 active contexts)
;;;;     with CrlImportDateCheck (1) initially 1 (libnx); GetContextCount
;;;;     (1) returns the live count. SetInterfaceVersion (5) and
;;;;     FlushSessionCache (6) are @stub in ssl.swipc and answer success.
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

(in-package :sys.horizon.service)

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
               *ssl-conn-cache-mode* *ssl-conn-reneg* *ssl-conn-verify-err* *ssl-conn-host-len*)
         (type (simple-array (signed-byte 32) (64)) *ssl-conn-fd*)
         (type (simple-array (unsigned-byte 8) (16384)) *ssl-conn-host*)
         (type (unsigned-byte 32) *ssl-contexts* *ssl-said*))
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
(defparameter *ssl-conn-host* (make-array 16384 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *ssl-contexts* 0)
(defparameter *ssl-said* 0)

(defun ssl-reset ()
  "reset ssl and ssl:s state at boot (services-reset, hooks.lisp)"
  (dotimes (i ssl-ctx-max)
    (setf (aref *ssl-ctx-used* i) 0 (aref *ssl-ctx-conns* i) 0
          (aref *ssl-ctx-crl-date* i) 1 (aref *ssl-ctx-client-id* i) 0
          (aref *ssl-ctx-last-id* i) 0))
  (dotimes (i ssl-conn-max)
    (setf (aref *ssl-conn-used* i) 0 (aref *ssl-conn-fd* i) -1
          (aref *ssl-conn-opts* i) 0 (aref *ssl-conn-host-len* i) 0))
  (setq *ssl-contexts* 0 *ssl-said* 0)
  nil)

(defun ssl-obj-freed (o)
  "release context or connection slot when object O loses its last reference"
  (declare (type (unsigned-byte 32) o))
  (let ((iface (aref *obj-iface* o)) (slot (aref *obj-data* o)))
    (declare (type (unsigned-byte 32) iface slot))
    (cond ((= iface (iface-of "nn::ssl::sf::ISslContext"))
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
             (setf (aref *ssl-conn-used* slot) 0)))))
  nil)

(defun ssl-say-once (bit)
  (declare (type (unsigned-byte 32) bit))
  (if (logbitp bit *ssl-said*) nil (progn (setq *ssl-said* (logior *ssl-said* (ash 1 bit))) t)))

(defun ssl-new-context (self)
  "allocate an ISslContext owned by session SELF -> (obj + 1), or 0"
  (declare (type (unsigned-byte 32) self))
  (let ((s (dotimes (i ssl-ctx-max ssl-ctx-max) (when (= (aref *ssl-ctx-used* i) 0) (return i)))))
    (declare (type (unsigned-byte 32) s))
    (if (= s ssl-ctx-max)
        0
        (let ((o (obj-new (iface-of "nn::ssl::sf::ISslContext") (aref *obj-name* self))))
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

(defmacro define-ssl-service (prefix iface)
  `(defservice ,prefix ,iface
     (create-context
      (let ((c (ssl-new-context self)))
        (declare (type (unsigned-byte 32) c))
        (if (= c 0) rc-ssl-insufficient-memory (progn (setq context c) rc-ok))))
     (get-context-count (setq count *ssl-contexts*) rc-ok)
     (get-certificates
      (let ((r (ssl-write-certs certificates certificates-size)))
        (declare (type (unsigned-byte 32) r))
        (when (= r rc-ok) (setq count 0))
        r))
     (get-certificate-buf-size (setq size ssl-cert-info-size) rc-ok)))

(define-ssl-service ssl "nn::ssl::sf::ISslService")
(define-ssl-service ssls "nn::ssl::sf::ISslServiceForSystem")

(defservice sslctx "nn::ssl::sf::ISslContext"
  (set-option
   (let ((ctx (aref *obj-data* self)))
     (declare (type (unsigned-byte 32) ctx))
     (if (/= option ssl-ctx-crl-date-check)
         rc-ssl-invalid-option
         (progn (setf (aref *ssl-ctx-crl-date* ctx) (wrap 32 value)) rc-ok))))
  (get-option
   (let ((ctx (aref *obj-data* self)))
     (declare (type (unsigned-byte 32) ctx))
     (if (/= option ssl-ctx-crl-date-check)
         rc-ssl-invalid-option
         (progn (setq value (sext 32 (aref *ssl-ctx-crl-date* ctx))) rc-ok))))
  (create-connection
   (let ((c (ssl-new-connection self (aref *obj-data* self))))
     (declare (type (unsigned-byte 32) c))
     (if (= c 0) rc-ssl-insufficient-memory (progn (setq connection c) rc-ok))))
  (get-connection-count
   (setq count (aref *ssl-ctx-conns* (aref *obj-data* self)))
   rc-ok)
  (import-server-pki
   (let ((ctx (aref *obj-data* self)))
     (declare (type (unsigned-byte 32) ctx))
     (cond ((and (/= format ssl-cert-pem) (/= format ssl-cert-der)) rc-ssl-invalid-option)
           ((or (= certificates 0) (= certificates-size 0)) rc-ssl-bad-certificate)
           (t (let ((next (+ (aref *ssl-ctx-last-id* ctx) 1)))
                (declare (type (unsigned-byte 64) next))
                (setf (aref *ssl-ctx-last-id* ctx) next)
                (setq id next)
                rc-ok)))))
  (import-client-pki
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
  (register-internal-pki
   (let ((ctx (aref *obj-data* self)))
     (declare (type (unsigned-byte 32) ctx))
     (cond ((/= pki ssl-internal-pki-device-cert) rc-ssl-invalid-option)
           ((/= (aref *ssl-ctx-client-id* ctx) 0) rc-ssl-client-pki-already-registered)
           (t (let ((next (+ (aref *ssl-ctx-last-id* ctx) 1)))
                (declare (type (unsigned-byte 64) next))
                (setf (aref *ssl-ctx-last-id* ctx) next
                      (aref *ssl-ctx-client-id* ctx) next)
                (setq id next)
                rc-ok))))))

(defservice sslconn "nn::ssl::sf::ISslConnection"
  (set-socket-descriptor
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
  (set-host-name (ssl-set-host (aref *obj-data* self) name name-size) rc-ok)
  (set-verify-option (setf (aref *ssl-conn-verify* (aref *obj-data* self)) option) rc-ok)
  (set-io-mode
   (let ((s (aref *obj-data* self)))
     (declare (type (unsigned-byte 32) s))
     (cond ((= (aref *ssl-conn-fd* s) -1) rc-ssl-no-socket)
           ((and (/= mode ssl-io-blocking) (/= mode ssl-io-nonblocking)) rc-ssl-invalid-option)
           (t (setf (aref *ssl-conn-io-mode* s) mode) rc-ok))))
  (get-socket-descriptor
   (let ((s (aref *obj-data* self)))
     (declare (type (unsigned-byte 32) s))
     (if (= (aref *ssl-conn-fd* s) -1)
         rc-ssl-no-socket
         (progn (setq fd (aref *ssl-conn-fd* s)) rc-ok))))
  (get-host-name (setq size (ssl-get-host (aref *obj-data* self) name name-size)) rc-ok)
  (get-verify-option (setq option (aref *ssl-conn-verify* (aref *obj-data* self))) rc-ok)
  (get-io-mode (setq mode (aref *ssl-conn-io-mode* (aref *obj-data* self))) rc-ok)
  (do-handshake (ssl-tls-refused (aref *obj-data* self)))
  (do-handshake-get-server-cert (ssl-tls-refused (aref *obj-data* self)))
  (read (ssl-tls-refused (aref *obj-data* self)))
  (write (ssl-tls-refused (aref *obj-data* self)))
  (pending
   (let ((s (aref *obj-data* self)))
     (declare (type (unsigned-byte 32) s))
     (if (= (aref *ssl-conn-fd* s) -1) rc-ssl-no-socket (progn (setq size 0) rc-ok))))
  (peek (ssl-tls-refused (aref *obj-data* self)))
  (poll
   (let ((s (aref *obj-data* self)))
     (declare (type (unsigned-byte 32) s))
     (if (= (aref *ssl-conn-fd* s) -1) rc-ssl-no-socket (progn (setq revents 0) rc-ok))))
  (get-verify-cert-error
   (let* ((s (aref *obj-data* self)) (r (aref *ssl-conn-verify-err* s)))
     (declare (type (unsigned-byte 32) s r))
     (setf (aref *ssl-conn-verify-err* s) 0)
     r))
  (get-needed-server-cert-buffer-size (setq size 0) rc-ok)
  (set-session-cache-mode (setf (aref *ssl-conn-cache-mode* (aref *obj-data* self)) mode) rc-ok)
  (get-session-cache-mode (setq mode (aref *ssl-conn-cache-mode* (aref *obj-data* self))) rc-ok)
  (set-renegotiation-mode (setf (aref *ssl-conn-reneg* (aref *obj-data* self)) mode) rc-ok)
  (get-renegotiation-mode (setq mode (aref *ssl-conn-reneg* (aref *obj-data* self))) rc-ok)
  (set-option
   (let ((s (aref *obj-data* self)))
     (declare (type (unsigned-byte 32) s))
     (if (or (>= option ssl-opt-count)
             (and (= option ssl-opt-do-not-close) (/= (aref *ssl-conn-fd* s) -1)))
         rc-ssl-invalid-option
         (let ((m (ash 1 option)) (cur (aref *ssl-conn-opts* s)))
           (declare (type (unsigned-byte 8) m cur))
           (setf (aref *ssl-conn-opts* s) (if (/= value 0) (logior cur m) (logand cur (logxor m #xFF))))
           rc-ok))))
  (get-option
   (let ((s (aref *obj-data* self)))
     (declare (type (unsigned-byte 32) s))
     (if (>= option ssl-opt-count)
         rc-ssl-invalid-option
         (progn (setq value (if (logbitp option (aref *ssl-conn-opts* s)) 1 0)) rc-ok))))
  (get-cipher-info
   (let ((s (aref *obj-data* self)))
     (declare (type (unsigned-byte 32) s))
     (if (= (aref *ssl-conn-fd* s) -1)
         rc-ssl-no-socket
         (progn
           (when (/= info 0) (dotimes (i (min ssl-cipher-info-size info-size)) (ww8 (+ info i) 0)))
           rc-ok))))
  (set-next-alpn-proto
   (let ((s (aref *obj-data* self)))
     (declare (type (unsigned-byte 32) s))
     (cond ((= (aref *ssl-conn-fd* s) -1) rc-ssl-no-socket)
           ((not (ssl-alpn-valid-p protocols protocols-size)) rc-ssl-invalid-option)
           (t rc-ok))))
  (get-next-alpn-proto
   (let ((s (aref *obj-data* self)))
     (declare (type (unsigned-byte 32) s))
     (if (= (aref *ssl-conn-fd* s) -1)
         rc-ssl-no-socket
         (progn (setq state ssl-alpn-no-support size 0) rc-ok)))))
