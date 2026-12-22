;;;; ssl.lisp - ssl:C, 3DS SSL/TLS client & cryptographic PRNG service.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After 3dbrew ("SSL Services"), libctru's sslc.h, and Azahar's
;;;; core/hle/service/ssl/ssl_c.cpp [AZAHAR] (unverified on a console):
;;;;
;;;;   * Tracks up to 8 SSL contexts, 8 root certificate chains, and 8 client
;;;;     certificate contexts with options, state transitions, and bindings.
;;;;   * Implements Initialize (#x01), CreateContext (#x02), RootCertChain
;;;;     lifecycle (#x03-#x07), ClientCertContext lifecycle (#x08-#x0A),
;;;;     SetRootCertChain/SetClientCertContext (#x0E-#x0F), GenerateRandomData
;;;;     (#x11, deterministic xorshift32 PRNG), InitializeConnectionSession
;;;;     (#x12), StartConnection/StartConnectionGetOut (#x13-#x14), Read/ReadPeek/
;;;;     Write (#x15-#x17), ContextSetRootCertChain/ClientCert (#x18-#x19),
;;;;     ContextClearOpt/GetState/SetOpt (#x1B, #x1D-#x1E), DestroyContext (#x1F),
;;;;     and ContextInitSharedmem (#x20).
;;;;
;;;; Each body reads the request before it writes the reply over it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::ssl" :services ("ssl:C") :commands ())

(defconstant +ssl-max-slots+ 8)
(defconstant +ssl-state-created+ 0)
(defconstant +ssl-state-session-init+ 1)
(defconstant +ssl-state-connected+ 2)

(declaim (type u32 *ssl-initialized* *ssl-prng*)
         (type (simple-array u8 (8)) *ssl-ctx-used* *ssl-chain-used* *ssl-ccert-used*)
         (type (simple-array u32 (8)) *ssl-ctx-sockfd* *ssl-ctx-opt* *ssl-ctx-state*
               *ssl-ctx-chain* *ssl-ctx-ccert* *ssl-chain-certs*))

(defparameter *ssl-initialized* 0)
(defparameter *ssl-prng* #x53534C33)
(defparameter *ssl-ctx-used* (make-array 8 :element-type 'u8 :initial-element 0))
(defparameter *ssl-ctx-sockfd* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *ssl-ctx-opt* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *ssl-ctx-state* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *ssl-ctx-chain* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *ssl-ctx-ccert* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *ssl-chain-used* (make-array 8 :element-type 'u8 :initial-element 0))
(defparameter *ssl-chain-certs* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *ssl-ccert-used* (make-array 8 :element-type 'u8 :initial-element 0))

(defun ssl-reset ()
  (setq *ssl-initialized* 0 *ssl-prng* #x53534C33)
  (dotimes (i +ssl-max-slots+)
    (setf (aref *ssl-ctx-used* i) 0
          (aref *ssl-ctx-sockfd* i) 0
          (aref *ssl-ctx-opt* i) 0
          (aref *ssl-ctx-state* i) 0
          (aref *ssl-ctx-chain* i) 0
          (aref *ssl-ctx-ccert* i) 0
          (aref *ssl-chain-used* i) 0
          (aref *ssl-chain-certs* i) 0
          (aref *ssl-ccert-used* i) 0))
  nil)

(defun ssl-reply (normal translate)
  (declare (type u32 normal translate))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 +ok+)
  (dotimes (k (- normal 1)) (out (+ k 2) 0))
  nil)

(defun ssl-next-rand ()
  "deterministic xorshift32 step -> u32"
  (let ((x *ssl-prng*))
    (declare (type u32 x))
    (when (= x 0) (setq x #x53534C33))
    (setq x (logxor x (logand (ash x 13) #xFFFFFFFF)))
    (setq x (logxor x (ash x -17)))
    (setq x (logxor x (logand (ash x 5) #xFFFFFFFF)))
    (setq *ssl-prng* x)
    x))

(defun ssl-alloc-ctx ()
  (let ((found +ssl-max-slots+))
    (declare (type u32 found))
    (dotimes (i +ssl-max-slots+)
      (when (and (= found +ssl-max-slots+) (= (aref *ssl-ctx-used* i) 0))
        (setq found i)))
    found))

(defun ssl-valid-ctx (id)
  (declare (type u32 id))
  (and (>= id 1) (<= id +ssl-max-slots+) (= (aref *ssl-ctx-used* (- id 1)) 1)))

(defun ssl-alloc-chain ()
  (let ((found +ssl-max-slots+))
    (declare (type u32 found))
    (dotimes (i +ssl-max-slots+)
      (when (and (= found +ssl-max-slots+) (= (aref *ssl-chain-used* i) 0))
        (setq found i)))
    found))

(defun ssl-valid-chain (id)
  (declare (type u32 id))
  (and (>= id 1) (<= id +ssl-max-slots+) (= (aref *ssl-chain-used* (- id 1)) 1)))

(defun ssl-alloc-ccert ()
  (let ((found +ssl-max-slots+))
    (declare (type u32 found))
    (dotimes (i +ssl-max-slots+)
      (when (and (= found +ssl-max-slots+) (= (aref *ssl-ccert-used* i) 0))
        (setq found i)))
    found))

(defun ssl-valid-ccert (id)
  (declare (type u32 id))
  (and (>= id 1) (<= id +ssl-max-slots+) (= (aref *ssl-ccert-used* (- id 1)) 1)))

(defun ssl-cmd-create-context ()
  (let ((sockfd (in 1)) (opt (in 2)) (slot (ssl-alloc-ctx)))
    (declare (type u32 sockfd opt slot))
    (if (= slot +ssl-max-slots+)
        (ipc-error +r-out-of-memory+)
        (progn
          (setf (aref *ssl-ctx-used* slot) 1
                (aref *ssl-ctx-sockfd* slot) sockfd
                (aref *ssl-ctx-opt* slot) opt
                (aref *ssl-ctx-state* slot) +ssl-state-created+
                (aref *ssl-ctx-chain* slot) 0
                (aref *ssl-ctx-ccert* slot) 0)
          (ssl-reply 2 0)
          (out 2 (+ slot 1)))))
  nil)

(defun ssl-cmd-create-chain ()
  (let ((slot (ssl-alloc-chain)))
    (declare (type u32 slot))
    (if (= slot +ssl-max-slots+)
        (ipc-error +r-out-of-memory+)
        (progn
          (setf (aref *ssl-chain-used* slot) 1
                (aref *ssl-chain-certs* slot) 0)
          (ssl-reply 2 0)
          (out 2 (+ slot 1)))))
  nil)

(defun ssl-cmd-destroy-chain ()
  (let ((id (in 1)))
    (declare (type u32 id))
    (if (ssl-valid-chain id)
        (progn
          (setf (aref *ssl-chain-used* (- id 1)) 0
                (aref *ssl-chain-certs* (- id 1)) 0)
          (ssl-reply 1 0))
        (ipc-error +r-not-found+)))
  nil)

(defun ssl-cmd-chain-add-cert ()
  (let ((id (in 1)))
    (declare (type u32 id))
    (if (ssl-valid-chain id)
        (let* ((idx (- id 1))
               (n (+ (aref *ssl-chain-certs* idx) 1)))
          (declare (type u32 idx n))
          (setf (aref *ssl-chain-certs* idx) n)
          (ssl-reply 2 0)
          (out 2 n))
        (ipc-error +r-not-found+)))
  nil)

(defun ssl-cmd-chain-remove-cert ()
  (let ((id (in 1)))
    (declare (type u32 id))
    (if (ssl-valid-chain id)
        (let ((idx (- id 1)))
          (declare (type u32 idx))
          (when (> (aref *ssl-chain-certs* idx) 0)
            (setf (aref *ssl-chain-certs* idx) (- (aref *ssl-chain-certs* idx) 1)))
          (ssl-reply 1 0))
        (ipc-error +r-not-found+)))
  nil)

(defun ssl-cmd-open-ccert ()
  (let ((slot (ssl-alloc-ccert)))
    (declare (type u32 slot))
    (if (= slot +ssl-max-slots+)
        (ipc-error +r-out-of-memory+)
        (progn
          (setf (aref *ssl-ccert-used* slot) 1)
          (ssl-reply 2 0)
          (out 2 (+ slot 1)))))
  nil)

(defun ssl-cmd-close-ccert ()
  (let ((id (in 1)))
    (declare (type u32 id))
    (if (ssl-valid-ccert id)
        (progn
          (setf (aref *ssl-ccert-used* (- id 1)) 0)
          (ssl-reply 1 0))
        (ipc-error +r-not-found+)))
  nil)

(defun ssl-cmd-generate-random ()
  ;; GenerateRandomData: (in 1)=size, (in 2)=desc, (in 3)=ea
  (let ((sz (min (in 1) #x1000)) (ea (in 3)) (w 0))
    (declare (type u32 sz ea w))
    (unless (or (= ea 0) (= sz 0))
      (dotimes (i sz)
        (when (= (logand i 3) 0) (setq w (ssl-next-rand)))
        (wr8 (+ ea i) (logand w #xFF))
        (setq w (ash w -8))))
    (ssl-reply 1 0))
  nil)

(defun ssl-cmd-set-chain ()
  (let ((ctx (in 1)) (chain (in 2)))
    (declare (type u32 ctx chain))
    (if (and (ssl-valid-ctx ctx) (ssl-valid-chain chain))
        (progn (setf (aref *ssl-ctx-chain* (- ctx 1)) chain) (ssl-reply 1 0))
        (ipc-error +r-not-found+)))
  nil)

(defun ssl-cmd-set-ccert ()
  (let ((ctx (in 1)) (ccert (in 2)))
    (declare (type u32 ctx ccert))
    (if (and (ssl-valid-ctx ctx) (ssl-valid-ccert ccert))
        (progn (setf (aref *ssl-ctx-ccert* (- ctx 1)) ccert) (ssl-reply 1 0))
        (ipc-error +r-not-found+)))
  nil)

(defun ssl-run ()
  (case *ipc-cmd*
    (#x01 (setq *ssl-initialized* 1) (ssl-reply 1 0))         ; Initialize
    (#x02 (ssl-cmd-create-context))                           ; CreateContext
    (#x03 (ssl-cmd-create-chain))                             ; CreateRootCertChain
    (#x04 (ssl-cmd-destroy-chain))                            ; DestroyRootCertChain
    (#x05 (ssl-cmd-chain-add-cert))                           ; RootCertChainAddCert
    (#x06 (ssl-cmd-chain-add-cert))                           ; RootCertChainAddDefaultCert
    (#x07 (ssl-cmd-chain-remove-cert))                        ; RootCertChainRemoveCert
    (#x08 (ssl-cmd-open-ccert))                               ; OpenClientCertContext
    (#x09 (ssl-cmd-open-ccert))                               ; OpenDefaultClientCertContext
    (#x0A (ssl-cmd-close-ccert))                              ; CloseClientCertContext
    (#x0E (ssl-cmd-set-chain))                                ; SetRootCertChain
    (#x0F (ssl-cmd-set-ccert))                                ; SetClientCertContext
    (#x11 (ssl-cmd-generate-random))                          ; GenerateRandomData
    (#x12 (let ((ctx (in 1)))                                 ; InitializeConnectionSession
            (declare (type u32 ctx))
            (if (ssl-valid-ctx ctx)
                (progn (setf (aref *ssl-ctx-state* (- ctx 1)) +ssl-state-session-init+)
                       (ssl-reply 1 0))
                (ipc-error +r-not-found+))))
    ((#x13 #x14)                                              ; StartConnection / StartConnectionGetOut
     (let ((ctx (in 1)))
       (declare (type u32 ctx))
       (if (ssl-valid-ctx ctx)
           (progn (setf (aref *ssl-ctx-state* (- ctx 1)) +ssl-state-connected+)
                  (ssl-reply 3 0)
                  (out 2 0) (out 3 0))
           (ipc-error +r-not-found+))))
    ((#x15 #x16)                                              ; Read / ReadPeek
     (let ((ctx (in 1)))
       (declare (type u32 ctx))
       (if (ssl-valid-ctx ctx)
           (progn (ssl-reply 2 0) (out 2 0))
           (ipc-error +r-not-found+))))
    (#x17 (let ((ctx (in 1)) (sz (in 2)))                     ; Write
            (declare (type u32 ctx sz))
            (if (ssl-valid-ctx ctx)
                (progn (ssl-reply 2 0) (out 2 sz))
                (ipc-error +r-not-found+))))
    (#x18 (ssl-cmd-set-chain))                                ; ContextSetRootCertChain
    (#x19 (ssl-cmd-set-ccert))                                ; ContextSetClientCert
    (#x1B (let ((ctx (in 1)) (opt (in 2)))                    ; ContextClearOpt
            (declare (type u32 ctx opt))
            (if (ssl-valid-ctx ctx)
                (progn (setf (aref *ssl-ctx-opt* (- ctx 1))
                             (logand (aref *ssl-ctx-opt* (- ctx 1)) (lognot opt)))
                       (ssl-reply 1 0))
                (ipc-error +r-not-found+))))
    (#x1D (let ((ctx (in 1)))                                 ; ContextGetState
            (declare (type u32 ctx))
            (if (ssl-valid-ctx ctx)
                (progn (ssl-reply 2 0) (out 2 (aref *ssl-ctx-state* (- ctx 1))))
                (ipc-error +r-not-found+))))
    (#x1E (let ((ctx (in 1)) (opt (in 2)))                    ; ContextSetOpt
            (declare (type u32 ctx opt))
            (if (ssl-valid-ctx ctx)
                (progn (setf (aref *ssl-ctx-opt* (- ctx 1))
                             (logior (aref *ssl-ctx-opt* (- ctx 1)) opt))
                       (ssl-reply 1 0))
                (ipc-error +r-not-found+))))
    (#x1F (let ((ctx (in 1)))                                 ; DestroyContext
            (declare (type u32 ctx))
            (if (ssl-valid-ctx ctx)
                (progn (setf (aref *ssl-ctx-used* (- ctx 1)) 0
                             (aref *ssl-ctx-state* (- ctx 1)) 0)
                       (ssl-reply 1 0))
                (ipc-error +r-not-found+))))
    (#x20 (ssl-reply 1 0))                                    ; ContextInitSharedmem
    (t (ipc-unknown (iface-of "xspe::ctr::ssl") *ipc-cmd*)))
  nil)

(defun ipc-ssl () (ssl-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x02 #x03 #x04 #x05 #x06 #x07 #x08 #x09 #x0A #x0E #x0F
               #x11 #x12 #x13 #x14 #x15 #x16 #x17 #x18 #x19 #x1B #x1D #x1E #x1F #x20))
    (ctr-body-add "xspe::ctr::ssl" c 'ipc-ssl)))
