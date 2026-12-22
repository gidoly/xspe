;;;; dlp.lisp - dlp:SRVR and dlp:CLNT, Download Play Server & Client services.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After 3dbrew ("DLP Services") and Azahar's core/hle/service/dlp/
;;;; [AZAHAR] (unverified on a console):
;;;;
;;;;   * dlp:SRVR: full server state machine (NotInitialized -> NotAccepting ->
;;;;     Accepting -> Distributing), up to 8 tracked client nodes (AcceptClient /
;;;;     DisconnectClient / GetClientInfo / GetClientState), wireless reboot
;;;;     passphrase storage (16 bytes), and event description reporting.
;;;;   * dlp:CLNT: full client state machine (NotInitialized -> Idle -> Scanning
;;;;     -> Downloading), real kernel status event returned by Initialize (#x01),
;;;;     channel query/selection, and wireless reboot passphrase readback.
;;;;
;;;; Each body reads the request before it writes the reply over it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::dlp-srvr" :services ("dlp:SRVR") :commands ())
(defctr-interface "xspe::ctr::dlp-clnt" :services ("dlp:CLNT") :commands ())

(defconstant +dlp-srvr-uninit+ 0)
(defconstant +dlp-srvr-not-accepting+ 1)
(defconstant +dlp-srvr-accepting+ 2)
(defconstant +dlp-srvr-distributing+ 3)

(defconstant +dlp-clnt-uninit+ 0)
(defconstant +dlp-clnt-idle+ 1)
(defconstant +dlp-clnt-scanning+ 2)
(defconstant +dlp-clnt-downloading+ 3)

(defconstant +dlp-max-clients+ 8)

(declaim (type u32 *dlp-srvr-state* *dlp-srvr-event* *dlp-srvr-event-desc* *dlp-srvr-max-clients*
               *dlp-clnt-state* *dlp-clnt-event* *dlp-clnt-event-desc* *dlp-clnt-channel*)
         (type (simple-array u8 (8)) *dlp-cli-used* *dlp-cli-state*)
         (type (simple-array u32 (8)) *dlp-cli-node*)
         (type (simple-array u32 (4)) *dlp-passphrase*))

(defparameter *dlp-srvr-state* 0)
(defparameter *dlp-srvr-event* 0)
(defparameter *dlp-srvr-event-desc* 0)
(defparameter *dlp-srvr-max-clients* 0)
(defparameter *dlp-clnt-state* 0)
(defparameter *dlp-clnt-event* 0)
(defparameter *dlp-clnt-event-desc* 0)
(defparameter *dlp-clnt-channel* 11)
(defparameter *dlp-cli-used* (make-array 8 :element-type 'u8 :initial-element 0))
(defparameter *dlp-cli-state* (make-array 8 :element-type 'u8 :initial-element 0))
(defparameter *dlp-cli-node* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *dlp-passphrase* (make-array 4 :element-type 'u32 :initial-element 0))

(defun dlp-clear-clients ()
  (dotimes (i +dlp-max-clients+)
    (setf (aref *dlp-cli-used* i) 0 (aref *dlp-cli-state* i) 0 (aref *dlp-cli-node* i) 0))
  nil)

(defun dlp-reset ()
  (setq *dlp-srvr-state* +dlp-srvr-uninit+ *dlp-srvr-event* 0 *dlp-srvr-event-desc* 0
        *dlp-srvr-max-clients* 0
        *dlp-clnt-state* +dlp-clnt-uninit+ *dlp-clnt-event* 0 *dlp-clnt-event-desc* 0
        *dlp-clnt-channel* 11)
  (dlp-clear-clients)
  (dotimes (i 4) (setf (aref *dlp-passphrase* i) 0))
  nil)

(defun dlp-reply (normal translate)
  (declare (type u32 normal translate))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 +ok+)
  (dotimes (k (- normal 1)) (out (+ k 2) 0))
  nil)

(defun dlp-find-client (node-id)
  (declare (type u32 node-id))
  (let ((found +dlp-max-clients+))
    (declare (type u32 found))
    (dotimes (i +dlp-max-clients+)
      (when (and (= found +dlp-max-clients+)
                 (= (aref *dlp-cli-used* i) 1)
                 (= (aref *dlp-cli-node* i) node-id))
        (setq found i)))
    found))

(defun dlp-srvr-signal (desc)
  (declare (type u32 desc))
  (setq *dlp-srvr-event-desc* desc)
  (unless (= *dlp-srvr-event* 0) (signal-obj *dlp-srvr-event*))
  nil)

(defun dlp-clnt-signal (desc)
  (declare (type u32 desc))
  (setq *dlp-clnt-event-desc* desc)
  (unless (= *dlp-clnt-event* 0) (signal-obj *dlp-clnt-event*))
  nil)

;;; ---- dlp:SRVR ------------------------------------------------------------------------------------

(defun dlp-srvr-accept-client ()
  (let* ((nid (in 1)) (idx (dlp-find-client nid)))
    (declare (type u32 nid idx))
    (when (= idx +dlp-max-clients+)
      (dotimes (i +dlp-max-clients+)
        (when (and (= idx +dlp-max-clients+) (= (aref *dlp-cli-used* i) 0))
          (setq idx i))))
    (if (= idx +dlp-max-clients+)
        (ipc-error +r-out-of-memory+)
        (progn
          (setf (aref *dlp-cli-used* idx) 1
                (aref *dlp-cli-node* idx) nid
                (aref *dlp-cli-state* idx) 2)
          (dlp-srvr-signal 2)
          (dlp-reply 1 0))))
  nil)

(defun dlp-srvr-disconnect-client ()
  (let ((idx (dlp-find-client (in 1))))
    (declare (type u32 idx))
    (unless (= idx +dlp-max-clients+)
      (setf (aref *dlp-cli-used* idx) 0
            (aref *dlp-cli-state* idx) 0
            (aref *dlp-cli-node* idx) 0)
      (dlp-srvr-signal 3))
    (dlp-reply 1 0))
  nil)

(defun dlp-srvr-run ()
  (case *ipc-cmd*
    ((#x01 #x0E) (dlp-reply 2 0) (out 2 0))                   ; IsChild (not launched via DLP)
    ((#x02 #x0F)                                              ; Initialize / InitializeWithName
     (when (= *dlp-srvr-event* 0) (setq *dlp-srvr-event* (event-new 0)))
     (setq *dlp-srvr-state* +dlp-srvr-not-accepting+)
     (dlp-clear-clients)
     (dlp-srvr-signal 1)
     (dlp-reply 1 0))
    (#x03                                                     ; Finalize
     (setq *dlp-srvr-state* +dlp-srvr-uninit+ *dlp-srvr-event-desc* 0)
     (dlp-clear-clients)
     (dlp-reply 1 0))
    (#x04 (dlp-reply 2 0) (out 2 *dlp-srvr-state*))           ; GetServerState
    (#x05 (let ((d *dlp-srvr-event-desc*))                    ; GetEventDescription
            (declare (type u32 d))
            (setq *dlp-srvr-event-desc* 0)
            (dlp-reply 2 0)
            (out 2 d)))
    (#x06                                                     ; StartAccepting
     (if (= *dlp-srvr-state* +dlp-srvr-uninit+)
         (ipc-error +r-invalid-state+)
         (progn
           (setq *dlp-srvr-max-clients* (in 1) *dlp-srvr-state* +dlp-srvr-accepting+)
           (dlp-srvr-signal 1)
           (dlp-reply 1 0))))
    (#x07                                                     ; EndAccepting
     (if (= *dlp-srvr-state* +dlp-srvr-uninit+)
         (ipc-error +r-invalid-state+)
         (progn
           (setq *dlp-srvr-state* +dlp-srvr-not-accepting+)
           (dlp-reply 1 0))))
    (#x08                                                     ; StartDistribution
     (if (= *dlp-srvr-state* +dlp-srvr-uninit+)
         (ipc-error +r-invalid-state+)
         (progn
           (setq *dlp-srvr-state* +dlp-srvr-distributing+)
           (dlp-srvr-signal 4)
           (dlp-reply 1 0))))
    (#x09                                                     ; SendWirelessRebootPassphrase
     (dotimes (i 4) (setf (aref *dlp-passphrase* i) (in (+ 1 i))))
     (dlp-reply 1 0))
    (#x0A (dlp-srvr-accept-client))                           ; AcceptClient
    (#x0B (dlp-srvr-disconnect-client))                       ; DisconnectClient
    (#x0C                                                     ; GetClientInfo
     (let* ((nid (in 1)) (idx (dlp-find-client nid)))
       (declare (type u32 nid idx))
       (if (= idx +dlp-max-clients+)
           (ipc-error +r-not-found+)
           (progn
             (dlp-reply 4 0)
             (out 2 nid)
             (out 3 (aref *dlp-cli-state* idx))))))
    (#x0D                                                     ; GetClientState
     (let ((idx (dlp-find-client (in 1))))
       (declare (type u32 idx))
       (dlp-reply 2 0)
       (out 2 (if (= idx +dlp-max-clients+) 0 (aref *dlp-cli-state* idx)))))
    (t (ipc-unknown (iface-of "xspe::ctr::dlp-srvr") *ipc-cmd*)))
  nil)

;;; ---- dlp:CLNT ------------------------------------------------------------------------------------

(defun dlp-clnt-init ()
  (when (= *dlp-clnt-event* 0) (setq *dlp-clnt-event* (event-new 0)))
  (setq *dlp-clnt-state* +dlp-clnt-idle+)
  (let ((h (copy-handle *dlp-clnt-event*)))
    (declare (type u32 h))
    (if (= h 0)
        (ipc-error +r-out-of-handles+)
        (progn (dlp-reply 1 2) (out 2 0) (out 3 h))))
  nil)

(defun dlp-clnt-run ()
  (case *ipc-cmd*
    (#x01 (dlp-clnt-init))                                    ; Initialize -> status event handle
    (#x02 (setq *dlp-clnt-state* +dlp-clnt-uninit+ *dlp-clnt-event-desc* 0) ; Finalize
          (dlp-reply 1 0))
    (#x03 (let ((d *dlp-clnt-event-desc*))                    ; GetEventDesc
            (declare (type u32 d))
            (setq *dlp-clnt-event-desc* 0)
            (dlp-reply 2 0)
            (out 2 d)))
    (#x04 (dlp-reply 2 0) (out 2 *dlp-clnt-channel*))         ; GetChannel
    (#x05                                                     ; StartScan
     (if (= *dlp-clnt-state* +dlp-clnt-uninit+)
         (ipc-error +r-invalid-state+)
         (let ((ch (in 1)))
           (declare (type u32 ch))
           (unless (= ch 0) (setq *dlp-clnt-channel* ch))
           (setq *dlp-clnt-state* +dlp-clnt-scanning+)
           (dlp-clnt-signal 1)
           (dlp-reply 1 0))))
    (#x06                                                     ; StopScan
     (if (= *dlp-clnt-state* +dlp-clnt-uninit+)
         (ipc-error +r-invalid-state+)
         (progn
           (setq *dlp-clnt-state* +dlp-clnt-idle+)
           (dlp-clnt-signal 2)
           (dlp-reply 1 0))))
    (#x07 (dlp-reply 2 0) (out 2 0))                          ; PrepareForSystemDownload
    ((#x08 #x09)                                              ; StartSystemDownload / StartTitleDownload
     (if (= *dlp-clnt-state* +dlp-clnt-uninit+)
         (ipc-error +r-invalid-state+)
         (progn
           (setq *dlp-clnt-state* +dlp-clnt-downloading+)
           (dlp-reply 1 0))))
    (#x0A (dlp-reply 4 0) (out 2 *dlp-clnt-state*))           ; GetMyStatus
    (#x0B (dlp-reply 2 0) (out 2 0))                          ; GetConnectingNodes
    (#x0C (dlp-reply 1 0))                                    ; GetNodeInfo
    (#x0D                                                     ; GetWirelessRebootPassphrase
     (dlp-reply 5 0)
     (dotimes (i 4) (out (+ 2 i) (aref *dlp-passphrase* i))))
    (#x0E (setq *dlp-clnt-state* +dlp-clnt-idle+)             ; StopSession
          (dlp-reply 1 0))
    (#x0F (dlp-reply 2 0) (out 2 0))                          ; GetTitleInfoInOrder
    (#x10 (dlp-reply 1 0))                                    ; DeleteScanInfo
    (t (ipc-unknown (iface-of "xspe::ctr::dlp-clnt") *ipc-cmd*)))
  nil)

(defun ipc-dlp-srvr () (dlp-srvr-run))
(defun ipc-dlp-clnt () (dlp-clnt-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x02 #x03 #x04 #x05 #x06 #x07 #x08 #x09 #x0A #x0B #x0C #x0D #x0E #x0F))
    (ctr-body-add "xspe::ctr::dlp-srvr" c 'ipc-dlp-srvr))
  (dolist (c '(#x01 #x02 #x03 #x04 #x05 #x06 #x07 #x08 #x09 #x0A #x0B #x0C #x0D #x0E #x0F #x10))
    (ctr-body-add "xspe::ctr::dlp-clnt" c 'ipc-dlp-clnt)))
