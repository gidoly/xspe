;;;; http.lisp - http:C, 3DS HTTP client service.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After 3dbrew ("HTTP Services"), libctru's httpc.h, and Azahar's
;;;; core/hle/service/http/http_c.cpp [AZAHAR] (unverified on a console):
;;;;
;;;;   * Manages up to 8 HTTP request contexts with method, request state
;;;;     (NotStarted -> ReadyToDownload -> DownloadComplete), status code,
;;;;     headers/POST counters, SSL options, keep-alive, root cert chains,
;;;;     and a 256-byte response body buffer per context.
;;;;   * HTTP-SET-RESPONSE injects a response status code and body for a
;;;;     context so tests and host frontends can verify streaming ReceiveData.
;;;;   * Implements Initialize (#x01), CreateContext (#x02), CloseContext (#x03),
;;;;     CancelConnection (#x04), GetRequestState (#x05), GetDownloadSizeState
;;;;     (#x06), InitializeConnectionSession (#x08), BeginRequest (#x09),
;;;;     BeginRequestAsync (#x0A), ReceiveData (#x0B), ReceiveDataTimeout (#x0C),
;;;;     SetProxyDefault/SetProxy (#x0D-#x0E), AddRequestHeaderField (#x11),
;;;;     AddPostDataAscii (#x19), AddPostDataRaw (#x1B), SetKeepAlive (#x1F),
;;;;     GetResponseStatusCode/Timeout (#x22-#x23), SetSSLOpt/ClearOpt (#x24-#x25),
;;;;     SetRootCertChain (#x2B), RootCertChain lifecycle (#x2D-#x30), and
;;;;     Finalize (#x39).
;;;;
;;;; Each body reads the request before it writes the reply over it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::http" :services ("http:C") :commands ())

(defconstant +http-max-ctx+ 8)
(defconstant +http-body-cap+ 256)
(defconstant +http-state-not-started+ 1)
(defconstant +http-state-in-progress+ 2)
(defconstant +http-state-ready-to-download+ 5)
(defconstant +http-state-download-complete+ 7)

(declaim (type u32 *http-initialized*)
         (type (simple-array u8 (8)) *http-ctx-used* *http-chain-used*)
         (type (simple-array u32 (8)) *http-ctx-method* *http-ctx-state* *http-ctx-status*
               *http-ctx-ssl-opt* *http-ctx-keep-alive* *http-ctx-chain*
               *http-ctx-hdr-count* *http-ctx-post-bytes* *http-ctx-body-len* *http-ctx-body-pos*
               *http-chain-certs*)
         (type (simple-array u8 (2048)) *http-ctx-body*))

(defparameter *http-initialized* 0)
(defparameter *http-ctx-used* (make-array 8 :element-type 'u8 :initial-element 0))
(defparameter *http-ctx-method* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *http-ctx-state* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *http-ctx-status* (make-array 8 :element-type 'u32 :initial-element 200))
(defparameter *http-ctx-ssl-opt* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *http-ctx-keep-alive* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *http-ctx-chain* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *http-ctx-hdr-count* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *http-ctx-post-bytes* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *http-ctx-body-len* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *http-ctx-body-pos* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *http-chain-used* (make-array 8 :element-type 'u8 :initial-element 0))
(defparameter *http-chain-certs* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *http-ctx-body* (make-array 2048 :element-type 'u8 :initial-element 0))

(defun http-reset ()
  (setq *http-initialized* 0)
  (dotimes (i +http-max-ctx+)
    (setf (aref *http-ctx-used* i) 0
          (aref *http-ctx-method* i) 0
          (aref *http-ctx-state* i) 0
          (aref *http-ctx-status* i) 200
          (aref *http-ctx-ssl-opt* i) 0
          (aref *http-ctx-keep-alive* i) 0
          (aref *http-ctx-chain* i) 0
          (aref *http-ctx-hdr-count* i) 0
          (aref *http-ctx-post-bytes* i) 0
          (aref *http-ctx-body-len* i) 0
          (aref *http-ctx-body-pos* i) 0
          (aref *http-chain-used* i) 0
          (aref *http-chain-certs* i) 0))
  (dotimes (i 2048) (setf (aref *http-ctx-body* i) 0))
  nil)

(defun http-reply (normal translate)
  (declare (type u32 normal translate))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 +ok+)
  (dotimes (k (- normal 1)) (out (+ k 2) 0))
  nil)

(defun http-valid-ctx (id)
  (declare (type u32 id))
  (and (>= id 1) (<= id +http-max-ctx+) (= (aref *http-ctx-used* (- id 1)) 1)))

(defun http-valid-chain (id)
  (declare (type u32 id))
  (and (>= id 1) (<= id +http-max-ctx+) (= (aref *http-chain-used* (- id 1)) 1)))

(defun http-set-response (ctx-id status ea len)
  "inject HTTP response STATUS and body (LEN bytes from EA) into context CTX-ID"
  (declare (type u32 ctx-id status ea len))
  (when (http-valid-ctx ctx-id)
    (let* ((idx (- ctx-id 1))
           (n (min len +http-body-cap+))
           (base (* idx +http-body-cap+)))
      (declare (type u32 idx n base))
      (setf (aref *http-ctx-status* idx) status
            (aref *http-ctx-body-len* idx) n
            (aref *http-ctx-body-pos* idx) 0)
      (unless (= ea 0)
        (dotimes (i n) (setf (aref *http-ctx-body* (+ base i)) (rd8 (+ ea i)))))))
  nil)

(defun http-cmd-create-ctx ()
  (let ((method (in 2)) (found +http-max-ctx+))
    (declare (type u32 method found))
    (dotimes (i +http-max-ctx+)
      (when (and (= found +http-max-ctx+) (= (aref *http-ctx-used* i) 0))
        (setq found i)))
    (if (= found +http-max-ctx+)
        (ipc-error +r-out-of-memory+)
        (progn
          (setf (aref *http-ctx-used* found) 1
                (aref *http-ctx-method* found) method
                (aref *http-ctx-state* found) +http-state-not-started+
                (aref *http-ctx-status* found) 200
                (aref *http-ctx-ssl-opt* found) 0
                (aref *http-ctx-keep-alive* found) 0
                (aref *http-ctx-chain* found) 0
                (aref *http-ctx-hdr-count* found) 0
                (aref *http-ctx-post-bytes* found) 0
                (aref *http-ctx-body-len* found) 0
                (aref *http-ctx-body-pos* found) 0)
          (http-reply 2 0)
          (out 2 (+ found 1)))))
  nil)

(defun http-cmd-receive (ctx-id sz ea)
  (declare (type u32 ctx-id sz ea))
  (if (not (http-valid-ctx ctx-id))
      (ipc-error +r-not-found+)
      (let* ((idx (- ctx-id 1))
             (pos (aref *http-ctx-body-pos* idx))
             (len (aref *http-ctx-body-len* idx))
             (rem (if (> len pos) (- len pos) 0))
             (n (min sz rem))
             (base (* idx +http-body-cap+)))
        (declare (type u32 idx pos len rem n base))
        (unless (or (= ea 0) (= n 0))
          (dotimes (i n)
            (wr8 (+ ea i) (aref *http-ctx-body* (+ base pos i)))))
        (setf (aref *http-ctx-body-pos* idx) (+ pos n))
        (when (>= (+ pos n) len)
          (setf (aref *http-ctx-state* idx) +http-state-download-complete+))
        (http-reply 1 0)))
  nil)

(defun http-cmd-create-chain ()
  (let ((found +http-max-ctx+))
    (declare (type u32 found))
    (dotimes (i +http-max-ctx+)
      (when (and (= found +http-max-ctx+) (= (aref *http-chain-used* i) 0))
        (setq found i)))
    (if (= found +http-max-ctx+)
        (ipc-error +r-out-of-memory+)
        (progn
          (setf (aref *http-chain-used* found) 1
                (aref *http-chain-certs* found) 0)
          (http-reply 2 0)
          (out 2 (+ found 1)))))
  nil)

(defun http-run ()
  (case *ipc-cmd*
    (#x01 (setq *http-initialized* 1) (http-reply 1 0))        ; Initialize
    (#x02 (http-cmd-create-ctx))                               ; CreateContext
    (#x03 (let ((id (in 1)))                                   ; CloseContext
            (declare (type u32 id))
            (if (http-valid-ctx id)
                (progn (setf (aref *http-ctx-used* (- id 1)) 0
                             (aref *http-ctx-state* (- id 1)) 0)
                       (http-reply 1 0))
                (ipc-error +r-not-found+))))
    (#x04 (let ((id (in 1)))                                   ; CancelConnection
            (declare (type u32 id))
            (if (http-valid-ctx id)
                (progn (setf (aref *http-ctx-state* (- id 1)) +http-state-not-started+)
                       (http-reply 1 0))
                (ipc-error +r-not-found+))))
    (#x05 (let ((id (in 1)))                                   ; GetRequestState
            (declare (type u32 id))
            (if (http-valid-ctx id)
                (progn (http-reply 2 0) (out 2 (aref *http-ctx-state* (- id 1))))
                (ipc-error +r-not-found+))))
    (#x06 (let ((id (in 1)))                                   ; GetDownloadSizeState
            (declare (type u32 id))
            (if (http-valid-ctx id)
                (let ((idx (- id 1)))
                  (declare (type u32 idx))
                  (http-reply 3 0)
                  (out 2 (aref *http-ctx-body-pos* idx))
                  (out 3 (aref *http-ctx-body-len* idx)))
                (ipc-error +r-not-found+))))
    (#x08 (let ((id (in 1)))                                   ; InitializeConnectionSession
            (declare (type u32 id))
            (if (http-valid-ctx id) (http-reply 1 0) (ipc-error +r-not-found+))))
    ((#x09 #x0A)                                               ; BeginRequest / BeginRequestAsync
     (let ((id (in 1)))
       (declare (type u32 id))
       (if (http-valid-ctx id)
           (let ((idx (- id 1)))
             (declare (type u32 idx))
             (setf (aref *http-ctx-state* idx)
                   (if (> (aref *http-ctx-body-len* idx) (aref *http-ctx-body-pos* idx))
                       +http-state-ready-to-download+
                       +http-state-download-complete+))
             (http-reply 1 0))
           (ipc-error +r-not-found+))))
    (#x0B (http-cmd-receive (in 1) (in 2) (in 4)))              ; ReceiveData
    (#x0C (http-cmd-receive (in 1) (in 2) (in 6)))              ; ReceiveDataTimeout
    ((#x0D #x0E)                                               ; SetProxyDefault / SetProxy
     (let ((id (in 1)))
       (declare (type u32 id))
       (if (http-valid-ctx id) (http-reply 1 0) (ipc-error +r-not-found+))))
    (#x11 (let ((id (in 1)))                                   ; AddRequestHeaderField
            (declare (type u32 id))
            (if (http-valid-ctx id)
                (let ((idx (- id 1)))
                  (declare (type u32 idx))
                  (setf (aref *http-ctx-hdr-count* idx) (+ (aref *http-ctx-hdr-count* idx) 1))
                  (http-reply 1 0))
                (ipc-error +r-not-found+))))
    (#x19 (let ((id (in 1)) (nlen (in 2)) (vlen (in 3)))       ; AddPostDataAscii
            (declare (type u32 id nlen vlen))
            (if (http-valid-ctx id)
                (let ((idx (- id 1)))
                  (declare (type u32 idx))
                  (setf (aref *http-ctx-post-bytes* idx)
                        (+ (aref *http-ctx-post-bytes* idx) nlen vlen))
                  (http-reply 1 0))
                (ipc-error +r-not-found+))))
    (#x1B (let ((id (in 1)) (dlen (in 2)))                     ; AddPostDataRaw
            (declare (type u32 id dlen))
            (if (http-valid-ctx id)
                (let ((idx (- id 1)))
                  (declare (type u32 idx))
                  (setf (aref *http-ctx-post-bytes* idx)
                        (+ (aref *http-ctx-post-bytes* idx) dlen))
                  (http-reply 1 0))
                (ipc-error +r-not-found+))))
    (#x1F (let ((id (in 1)) (ka (logand (in 2) 1)))            ; SetKeepAlive
            (declare (type u32 id ka))
            (if (http-valid-ctx id)
                (progn (setf (aref *http-ctx-keep-alive* (- id 1)) ka) (http-reply 1 0))
                (ipc-error +r-not-found+))))
    ((#x22 #x23)                                               ; GetResponseStatusCode / Timeout
     (let ((id (in 1)))
       (declare (type u32 id))
       (if (http-valid-ctx id)
           (progn (http-reply 2 0) (out 2 (aref *http-ctx-status* (- id 1))))
           (ipc-error +r-not-found+))))
    (#x24 (let ((id (in 1)) (opt (in 2)))                      ; SetSSLOpt
            (declare (type u32 id opt))
            (if (http-valid-ctx id)
                (let ((idx (- id 1)))
                  (declare (type u32 idx))
                  (setf (aref *http-ctx-ssl-opt* idx) (logior (aref *http-ctx-ssl-opt* idx) opt))
                  (http-reply 1 0))
                (ipc-error +r-not-found+))))
    (#x25 (let ((id (in 1)) (opt (in 2)))                      ; SetSSLClearOpt
            (declare (type u32 id opt))
            (if (http-valid-ctx id)
                (let ((idx (- id 1)))
                  (declare (type u32 idx))
                  (setf (aref *http-ctx-ssl-opt* idx)
                        (logand (aref *http-ctx-ssl-opt* idx) (lognot opt)))
                  (http-reply 1 0))
                (ipc-error +r-not-found+))))
    (#x2B (let ((id (in 1)) (chain (in 2)))                    ; SetRootCertChain
            (declare (type u32 id chain))
            (if (and (http-valid-ctx id) (http-valid-chain chain))
                (progn (setf (aref *http-ctx-chain* (- id 1)) chain) (http-reply 1 0))
                (ipc-error +r-not-found+))))
    (#x2D (http-cmd-create-chain))                             ; CreateRootCertChain
    (#x2E (let ((chain (in 1)))                                ; DestroyRootCertChain
            (declare (type u32 chain))
            (if (http-valid-chain chain)
                (progn (setf (aref *http-chain-used* (- chain 1)) 0
                             (aref *http-chain-certs* (- chain 1)) 0)
                       (http-reply 1 0))
                (ipc-error +r-not-found+))))
    ((#x2F #x30)                                               ; RootCertChainAddCert / AddDefaultCert
     (let ((chain (in 1)))
       (declare (type u32 chain))
       (if (http-valid-chain chain)
           (let* ((idx (- chain 1))
                  (n (+ (aref *http-chain-certs* idx) 1)))
             (declare (type u32 idx n))
             (setf (aref *http-chain-certs* idx) n)
             (http-reply 2 0)
             (out 2 n))
           (ipc-error +r-not-found+))))
    (#x39 (setq *http-initialized* 0) (http-reply 1 0))        ; Finalize
    (t (ipc-unknown (iface-of "xspe::ctr::http") *ipc-cmd*)))
  nil)

(defun ipc-http () (http-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x02 #x03 #x04 #x05 #x06 #x08 #x09 #x0A #x0B #x0C #x0D #x0E
               #x11 #x19 #x1B #x1F #x22 #x23 #x24 #x25 #x2B #x2D #x2E #x2F #x30 #x39))
    (ctr-body-add "xspe::ctr::http" c 'ipc-http)))
