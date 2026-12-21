;; ssl and ssl:s (src/os/horizon/service/ssl.lisp) through sm: context
;; and connection pools, built-in CA certificate table, PKI imports,
;; options, ALPN validation, bsd socket binding, and TLS I/O refusals.
;; Each "ok" line checks a value against ScarletNX's tests/ssl_service.c
;; (at c2057750) or Switchbrew module 123 result codes.
(in-package :os.horizon.ipc)

(defconstant +in+ (+ +buf+ #x1000))
(defconstant +out+ (+ +buf+ #x2000))

(defun close-handle (h)
  (let ((cpu (aref os.horizon.kernel:*k-cpu* 0)))
    (setf (aref (a64-x cpu) 0) h)
    (os.horizon.kernel::svc-close-handle cpu)))

(defun bsd-call (h what cmd raw &rest keys)
  (apply #'request 4 cmd raw keys)
  (ask h what 3)
  (list (sext 32 (reply32 0)) (reply32 1)))

(defun sockaddr (a family port-be b0 b1 b2 b3)
  (dotimes (i 16) (ww8 (+ a i) 0))
  (ww8 a 16) (ww8 (+ a 1) family)
  (ww8 (+ a 2) (ldb (byte 8 8) port-be)) (ww8 (+ a 3) (ldb (byte 8 0) port-be))
  (ww8 (+ a 4) b0) (ww8 (+ a 5) b1) (ww8 (+ a 6) b2) (ww8 (+ a 7) b3))

(defun put-bytes (a bytes)
  (loop for b in bytes for i from 0 do (ww8 (+ a i) b)))

(boot)
(defparameter *bsd* (open-service "bsd:u"))
(request 4 0 '(0 0 0 0 0 0 0 0 0 0 #x10000 0) :pid t :copy (list #x77))
(ask *bsd* "bsd RegisterClient" 1)

(defparameter *ssl* (open-service "ssl"))
(defparameter *ssls* (open-service "ssl:s"))

(format t "~%---- built-in CA certificates and service stubs~%")
(ww32 +in+ #xFFFFFFFF)
(request 4 3 '() :a (list (list +in+ 4)))
(check "GetCertificateBufSize(All): 0x18 bytes" (list (ask *ssl* "GetCertificateBufSize" 1) (reply32 0)) '(0 #x18))
(dotimes (i #x20) (ww8 (+ +out+ i) #xEE))
(request 4 2 '() :a (list (list +in+ 4)) :b (list (list +out+ #x18)))
(check "GetCertificates(All): 0 entries, terminator {-1, -1, 0, 0}"
       (list (ask *ssl* "GetCertificates" 1) (reply32 0)
             (wr32 +out+) (wr32 (+ +out+ 4)) (wr64 (+ +out+ 8)) (wr64 (+ +out+ 16)))
       '(0 0 #xFFFFFFFF #xFFFFFFFF 0 0))
(request 4 2 '() :a (list (list +in+ 4)) :b (list (list +out+ #x10)))
(check "GetCertificates into 0x10 bytes: CertBufferTooSmall" (ask *ssl* "GetCertificates small" 1) #x1947B)

;; SetInterfaceVersion (5) and FlushSessionCache (6) on both ssl and ssl:s
(request 4 5 '(1))
(check "ssl SetInterfaceVersion (5)" (ask *ssl* "ssl SetInterfaceVersion" 0) 0)
(request 4 5 '(1))
(check "ssl:s SetInterfaceVersion (5)" (ask *ssls* "ssl:s SetInterfaceVersion" 0) 0)
(put-string +in+ "example.com" 12)
(request 4 6 '(0) :a (list (list +in+ 12)))
(check "ssl:s FlushSessionCache (6)" (list (ask *ssls* "ssl:s FlushSessionCache" 1) (reply32 0)) '(0 0))

(format t "~%---- contexts and PKI~%")
(defparameter *ctx* (ask-h *ssl* 0 '(1 0 0 0) "ssl CreateContext" :pid t))
(check "ssl CreateContext gives a handle" (/= *ctx* 0) t)
(defparameter *ctx2* (ask-h *ssls* 0 '(1 0 0 0) "ssl:s CreateContext" :pid t))
(check "ssl:s CreateContext shares the context pool" (/= *ctx2* 0) t)
(request 4 1 '())
(check "ssl GetContextCount: 2" (list (ask *ssl* "ssl GetContextCount" 1) (reply32 0)) '(0 2))
(request 4 1 '())
(check "ssl:s GetContextCount: 2" (list (ask *ssls* "ssl:s GetContextCount" 1) (reply32 0)) '(0 2))

(request 4 1 '(1))
(check "ISslContext GetOption(CrlImportDateCheck): initially 1" (list (ask *ctx* "GetOption(1)" 1) (reply32 0)) '(0 1))
(request 4 0 '(1 0))
(check "ISslContext SetOption(CrlImportDateCheck, 0)" (ask *ctx* "SetOption(1, 0)" 0) 0)
(request 4 1 '(1))
(check "ISslContext GetOption(CrlImportDateCheck): now 0" (list (ask *ctx* "GetOption(1)" 1) (reply32 0)) '(0 0))
(request 4 1 '(7))
(check "ISslContext GetOption(7): InvalidOption" (ask *ctx* "GetOption(7)" 1) #xFC7B)

(put-bytes +in+ '(#x30 #x82 #x01 #x00))
(request 4 4 '(2) :a (list (list +in+ 4)))
(check "ImportServerPki(Der) gives id 1" (list (ask *ctx* "ImportServerPki Der" 2) (reply64 0)) '(0 1))
(request 4 4 '(3) :a (list (list +in+ 4)))
(check "ImportServerPki(bad format): InvalidOption" (ask *ctx* "ImportServerPki bad" 2) #xFC7B)
(request 4 4 '(1) :a (list (list +in+ 0)))
(check "ImportServerPki(empty): BadCertificate" (ask *ctx* "ImportServerPki empty" 2) #x2667B)

(request 4 8 '(2))
(check "RegisterInternalPki(2): InvalidOption" (ask *ctx* "RegisterInternalPki 2" 2) #xFC7B)
(request 4 8 '(1))
(check "RegisterInternalPki(DeviceCert): id 2" (list (ask *ctx* "RegisterInternalPki 1" 2) (reply64 0)) '(0 2))
(request 4 8 '(1))
(check "RegisterInternalPki again: ClientPkiAlreadyRegistered" (ask *ctx* "RegisterInternalPki again" 2) #x1AE7B)
(request 4 5 '() :a (list (list +in+ 4) (list +in+ 0)))
(check "ImportClientPki after RegisterInternalPki: ClientPkiAlreadyRegistered"
       (ask *ctx* "ImportClientPki dup" 2) #x1AE7B)
(request 4 5 '() :a (list (list +in+ 4) (list +in+ 0)))
(check "ImportClientPki on context 2: id 1" (list (ask *ctx2* "ImportClientPki" 2) (reply64 0)) '(0 1))
(request 4 5 '() :a (list (list +in+ 4) (list +in+ 0)))
(check "ImportClientPki again on context 2: ClientPkiAlreadyRegistered"
       (ask *ctx2* "ImportClientPki again" 2) #x1AE7B)

(format t "~%---- connections, sockets, options, and TLS refusals~%")
(defparameter *conn* (ask-h *ctx* 2 '() "CreateConnection"))
(check "CreateConnection gives a handle" (/= *conn* 0) t)
(request 4 3 '())
(check "GetConnectionCount: 1" (list (ask *ctx* "GetConnectionCount" 1) (reply32 0)) '(0 1))

(request 4 6 '())
(check "GetVerifyOption default: PeerCa | HostName (3)" (list (ask *conn* "GetVerifyOption" 1) (reply32 0)) '(0 3))
(request 4 7 '())
(check "GetIoMode default: Blocking (1)" (list (ask *conn* "GetIoMode" 1) (reply32 0)) '(0 1))
(request 4 8 '())
(check "DoHandshake without socket: NoSocket" (ask *conn* "DoHandshake no socket" 0) #xCE7B)
(request 4 4 '())
(check "GetSocketDescriptor without socket: NoSocket" (ask *conn* "GetSocketDescriptor" 1) #xCE7B)
(request 4 12 '())
(check "Pending without socket: NoSocket" (ask *conn* "Pending" 1) #xCE7B)
(request 4 14 '(1 0))
(check "Poll without socket: NoSocket" (ask *conn* "Poll" 1) #xCE7B)

(request 4 0 '(99))
(check "SetSocketDescriptor(99): InvalidSocket" (ask *conn* "SetSocketDescriptor 99" 1) #xD47B)

;; loopback stream socket pair via bsd:u
(defparameter *l* (first (bsd-call *bsd* "Socket listener" 2 '(2 1 0))))
(sockaddr +in+ 2 0 127 0 0 1)
(bsd-call *bsd* "Bind listener" 13 (list *l*) :a (list (list +in+ 16)) :x (list (list 0 0 0)))
(bsd-call *bsd* "Listen" 18 (list *l* 4))
(bsd-call *bsd* "GetSockName listener" 16 (list *l*) :b (list (list +out+ 16)))
(defparameter *port* (logior (ash (wr8 (+ +out+ 2)) 8) (wr8 (+ +out+ 3))))

(request 4 0 (list *l*))
(check "SetSocketDescriptor on unconnected listener: NoConnection"
       (ask *conn* "SetSocketDescriptor unconnected" 1) #x1A07B)

(defparameter *fd* (first (bsd-call *bsd* "Socket client" 2 '(2 1 0))))
(sockaddr +in+ 2 *port* 127 0 0 1)
(check "bsd Connect client" (bsd-call *bsd* "Connect" 14 (list *fd*) :a (list (list +in+ 16)) :x (list (list 0 0 0))) '(0 0))

(request 4 0 (list *fd*))
(check "SetSocketDescriptor on connected fd: ok, returns fd"
       (list (ask *conn* "SetSocketDescriptor" 1) (sext 32 (reply32 0))) (list 0 *fd*))
(request 4 0 (list *fd*))
(check "SetSocketDescriptor again: AlreadyInUse" (ask *conn* "SetSocketDescriptor again" 1) #x1967B)
(request 4 4 '())
(check "GetSocketDescriptor: returns fd" (list (ask *conn* "GetSocketDescriptor" 1) (sext 32 (reply32 0))) (list 0 *fd*))

;; {u8 value, pad, u32 option}: raw word 0 = 1, raw word 1 = option
(request 4 22 '(1 0))
(check "SetOption(DoNotCloseSocket) after SetSocketDescriptor: InvalidOption"
       (ask *conn* "SetOption DoNotClose after" 0) #xFC7B)

(put-string +in+ "localhost" 10)
(request 4 1 '() :a (list (list +in+ 10)))
(check "SetHostName localhost" (ask *conn* "SetHostName" 0) 0)
(dotimes (i 32) (ww8 (+ +out+ i) #xEE))
(request 4 5 '() :b (list (list +out+ 32)))
(check "GetHostName: length 9, \"localhost\""
       (list (ask *conn* "GetHostName" 1) (reply32 0) (guest-string +out+ 32)) '(0 9 "localhost"))

(request 4 3 '(2))
(check "SetIoMode(NonBlocking)" (ask *conn* "SetIoMode 2" 0) 0)
(request 4 7 '())
(check "GetIoMode: 2" (list (ask *conn* "GetIoMode" 1) (reply32 0)) '(0 2))
(request 4 3 '(9))
(check "SetIoMode(9): InvalidOption" (ask *conn* "SetIoMode 9" 0) #xFC7B)

(request 4 2 '(1))
(check "SetVerifyOption(1)" (ask *conn* "SetVerifyOption" 0) 0)
(request 4 6 '())
(check "GetVerifyOption: 1" (list (ask *conn* "GetVerifyOption" 1) (reply32 0)) '(0 1))

(request 4 17 '(2))
(check "SetSessionCacheMode(2)" (ask *conn* "SetSessionCacheMode" 0) 0)
(request 4 18 '())
(check "GetSessionCacheMode: 2" (list (ask *conn* "GetSessionCacheMode" 1) (reply32 0)) '(0 2))

(request 4 20 '(2))
(check "SetRenegotiationMode(2)" (ask *conn* "SetRenegotiationMode" 0) 0)
(request 4 21 '())
(check "GetRenegotiationMode: 2" (list (ask *conn* "GetRenegotiationMode" 1) (reply32 0)) '(0 2))

(request 4 19 '())
(check "ISslConnection FlushSessionCache (19)" (ask *conn* "FlushSessionCache" 0) 0)
(request 4 15 '())
(check "GetVerifyCertError: 0" (ask *conn* "GetVerifyCertError" 0) 0)
(request 4 16 '())
(check "GetNeededServerCertBufferSize: 0" (list (ask *conn* "GetNeededServerCertBufferSize" 1) (reply32 0)) '(0 0))

;; ALPN
(put-bytes +in+ '(0 104))
(request 4 26 '() :a (list (list +in+ 2)))
(check "SetNextAlpnProto bad length 0: InvalidOption" (ask *conn* "SetNextAlpnProto bad" 0) #xFC7B)
(put-bytes +in+ '(2 104 50 8 104 116 116 112 47 49 46 49))
(request 4 26 '() :a (list (list +in+ 12)))
(check "SetNextAlpnProto h2 + http/1.1" (ask *conn* "SetNextAlpnProto ok" 0) 0)
(request 4 27 '() :b (list (list +out+ 16)))
(check "GetNextAlpnProto: NoSupport (0), 0" (list (ask *conn* "GetNextAlpnProto" 2) (reply32 0) (reply32 1)) '(0 0 0))

;; CipherInfo, Pending, Poll, and TLS I/O refusals
(dotimes (i #x48) (ww8 (+ +out+ i) #xEE))
(request 4 25 '(1) :b (list (list +out+ #x48)))
(check "GetCipherInfo zeroes 0x48 bytes"
       (list (ask *conn* "GetCipherInfo" 0) (wr32 +out+) (wr32 (+ +out+ #x44))) '(0 0 0))
(request 4 12 '())
(check "Pending with socket: 0" (list (ask *conn* "Pending" 1) (reply32 0)) '(0 0))
(request 4 14 '(1 0))
(check "Poll with socket: 0" (list (ask *conn* "Poll" 1) (reply32 0)) '(0 0))

(request 4 8 '())
(check "DoHandshake with socket: NetworkDown" (ask *conn* "DoHandshake" 0) #x1A87B)
(request 4 9 '() :b (list (list +out+ 64)))
(check "DoHandshakeGetServerCert with socket: NetworkDown" (ask *conn* "DoHandshakeGetServerCert" 2) #x1A87B)
(request 4 10 '() :b (list (list +out+ 64)))
(check "Read with socket: NetworkDown" (ask *conn* "Read" 1) #x1A87B)
(request 4 11 '() :a (list (list +in+ 4)))
(check "Write with socket: NetworkDown" (ask *conn* "Write" 1) #x1A87B)
(request 4 13 '() :b (list (list +out+ 64)))
(check "Peek with socket: NetworkDown" (ask *conn* "Peek" 1) #x1A87B)

;; DoNotCloseSocket set before SetSocketDescriptor returns -1 on connection 2
(defparameter *conn2* (ask-h *ctx* 2 '() "CreateConnection 2"))
(request 4 22 '(1 0))
(check "SetOption(DoNotCloseSocket, 1) before socket" (ask *conn2* "SetOption(0, 1)" 0) 0)
(request 4 22 '(1 1))
(check "SetOption(GetServerCertChain, 1)" (ask *conn2* "SetOption(1, 1)" 0) 0)
(request 4 23 '(1))
(check "GetOption(1): 1" (list (ask *conn2* "GetOption(1)" 1) (logand (reply32 0) #xFF)) '(0 1))
(request 4 23 '(2))
(check "GetOption(2): 0" (list (ask *conn2* "GetOption(2)" 1) (logand (reply32 0) #xFF)) '(0 0))
(request 4 23 '(9))
(check "GetOption(9): InvalidOption" (ask *conn2* "GetOption(9)" 1) #xFC7B)
(request 4 0 (list *fd*))
(check "SetSocketDescriptor with DoNotCloseSocket returns -1"
       (list (ask *conn2* "SetSocketDescriptor DoNotClose" 1) (sext 32 (reply32 0))) '(0 -1))

;; Closing handles releases connection and context slots
(close-handle *conn*)
(close-handle *conn2*)
(request 4 3 '())
(check "GetConnectionCount after closing both: 0" (list (ask *ctx* "GetConnectionCount" 1) (reply32 0)) '(0 0))
(close-handle *ctx*)
(close-handle *ctx2*)
(request 4 1 '())
(check "GetContextCount after closing both: 0" (list (ask *ssls* "GetContextCount" 1) (reply32 0)) '(0 0))

;; ISslServiceForSystem CreateContextForSystem, shared pool, per-connection IO timeout, PKI removal
(let ((ctxs (ask-h *ssls* 100 '(0 0 #x10002 0) "CreateContextForSystem" :pid t)))
  (check "CreateContextForSystem non-zero" (/= ctxs 0) t)
  (request 4 1 '())
  (check "GetContextCount after CreateContextForSystem: 1" (list (ask *ssls* "GetContextCount sys" 1) (reply32 0)) '(0 1))
  (request 4 1 '(1))
  (check "ISslContextForSystem default CrlImportDateCheck: 1" (list (ask ctxs "GetOption sys 1" 1) (reply32 0)) '(0 1))
  (request 4 0 '(1 0))
  (check "ISslContextForSystem SetOption(1, 0)" (ask ctxs "SetOption sys 1=0" 0) 0)
  (request 4 1 '(1))
  (check "ISslContextForSystem GetOption(1): 0" (list (ask ctxs "GetOption sys 1=0" 1) (reply32 0)) '(0 0))
  (request 4 0 '(9 0))
  (check "ISslContextForSystem SetOption(9): InvalidOption" (ask ctxs "SetOption sys bad" 0) #xFC7B)
  (let ((c1 (ask-h ctxs 2 '() "ISslContextForSystem CreateConnection"))
        (c2 (ask-h ctxs 100 '() "ISslContextForSystem CreateConnectionEx")))
    (request 4 3 '())
    (check "ISslContextForSystem GetConnectionCount: 2" (list (ask ctxs "GetConnectionCount sys" 1) (reply32 0)) '(0 2))
    (request 4 34 '(1500))
    (ask c1 "c1 SetIoTimeout 1500" 0)
    (request 4 34 '(3000))
    (ask c2 "c2 SetIoTimeout 3000" 0)
    (check "ISslConnection SetIoTimeout/GetIoTimeout isolated per connection"
           (list (progn (request 4 35 '()) (ask c1 "c1 GetIoTimeout" 1)) (reply32 0)
                 (progn (request 4 35 '()) (ask c2 "c2 GetIoTimeout" 1)) (reply32 0))
           '(0 1500 0 3000))
    (put-bytes +in+ '(1 2 3 4))
    (request 4 12 '(1) :a (list (list +in+ 4) (list +in+ 4)))
    (let ((rc (ask ctxs "ImportClientCertKeyPki" 2))
          (cid (reply64 0)))
      (check "ImportClientCertKeyPki non-zero id" (list rc (> cid 0)) '(0 t))
      (request 4 5 '() :a (list (list +in+ 4) (list +in+ 4)))
      (check "ImportClientPki duplicate -> ClientPkiAlreadyRegistered" (ask ctxs "ImportClientPki dup" 2) #x1AE7B)
      (request 4 7 (list (lo cid) (hi cid)))
      (check "RemoveClientPki" (ask ctxs "RemoveClientPki" 0) 0)
      (request 4 5 '() :a (list (list +in+ 4) (list +in+ 4)))
      (check "ImportClientPki after RemoveClientPki -> 0" (ask ctxs "ImportClientPki after remove" 2) 0))
    (close-handle c1)
    (close-handle c2))
  (close-handle ctxs)
  (request 4 1 '())
  (check "GetContextCount after closing CreateContextForSystem: 0" (list (ask *ssls* "GetContextCount sys0" 1) (reply32 0)) '(0 0)))

(check "ssl-obj-freed resets *ssl-conn-fd* to -1"
       (list (aref os.horizon.service::*ssl-conn-fd* 0)
             (aref os.horizon.service::*ssl-conn-fd* 1))
       '(-1 -1))
(setf (aref os.horizon.service::*ssl-conn-verify* 0) 0
      (aref os.horizon.service::*ssl-conn-io-mode* 0) 2
      (aref os.horizon.service::*ssl-conn-reneg* 0) 0)
(os.horizon.service::ssl-reset)
(check "ssl-reset restores default verify/io-mode/reneg"
       (list (aref os.horizon.service::*ssl-conn-verify* 0)
             (aref os.horizon.service::*ssl-conn-io-mode* 0)
             (aref os.horizon.service::*ssl-conn-reneg* 0))
       '(3 1 1))

(format t "requests with no body here: ~D, to undeclared commands: ~D~%" *ipc-todo* *ipc-unknown*)
