;;;; ios_net.lisp - Wii IOS offline network and config devices (/dev/net/ncd/manage, /dev/net/kd/request, /dev/net/ip/top, /dev/net/ssl).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after ios_fs.lisp and before hollywood.lisp (package :sys.gc).
;;;; Provides deterministic offline stubs so Wii titles pass network/NWC24
;;;; initialization cleanly without crashing or logging unknown-device errors:
;;;;   - /dev/net/ncd/manage: lock/unlock wireless driver, read config,
;;;;     link status (0 = offline), synthetic Nintendo MAC (00:17:AB:00:00:02)
;;;;   - /dev/net/kd/request: NWC24 socket/scheduler ioctls returning 0
;;;;   - /dev/net/ip/top: SO_STARTUP, SO_CLEANUP, SO_GETHOSTID (0),
;;;;     SO_GETINTERFACEOPT (zeroed), other socket ops returning SO_ENETDOWN (-51)
;;;;   - /dev/net/ssl: 8-slot context table, cert/CA setup returning 0,
;;;;     connect/handshake/read/write returning SSL_ERR_FAILED (-1) offline
;;;;
;;;; Live Wii game behavior: UNVERIFIED (covered by unit tests wii_net_crypto, wii_ssl).

(in-package :sys.gc)

(defconstant +so-enetdown+ #xFFFFFFCD)  ; -51 (SO_ENETDOWN)
(defconstant +ssl-max-ctx+ 8)
(defconstant +ssl-err-failed+ #xFFFFFFFF)      ; -1 (SSL_ERR_FAILED)
(defconstant +ssl-err-id+ #xFFFFFFFB)          ; -5 (SSL_ERR_ID)
(defconstant +ssl-err-no-free-ctx+ #xFFFFFFFA) ; -6 (SSL_ERR_NO_FREE_CTX)

(declaim (type u32 *ios-net-said* *ios-ncd-lock-id*))
(declaim (type (simple-array u8 (8)) *ssl-ctx-used*))
(declaim (type (simple-array u32 (8)) *ssl-ctx-opt*))

(defparameter *ios-net-said* 0)
(defparameter *ios-ncd-lock-id* 0)
(defparameter *ssl-ctx-used* (make-array 8 :element-type 'u8 :initial-element 0))
(defparameter *ssl-ctx-opt* (make-array 8 :element-type 'u32 :initial-element 0))

(defun ios-net-reset ()
  "reset Wii IOS network/config device state"
  (setq *ios-net-said* 0 *ios-ncd-lock-id* 0)
  (dotimes (i +ssl-max-ctx+)
    (setf (aref *ssl-ctx-used* i) 0
          (aref *ssl-ctx-opt* i) 0))
  nil)

;;; ---- /dev/net/ncd/manage ---------------------------------------------------------------------

(defun ncd-write-mac (pa)
  "write synthetic 6-byte Nintendo wireless MAC (00:17:AB:00:00:02) to guest PA"
  (declare (type u32 pa))
  (gc-write8 pa #x00)
  (gc-write8 (+ pa 1) #x17)
  (gc-write8 (+ pa 2) #xAB)
  (gc-write8 (+ pa 3) #x00)
  (gc-write8 (+ pa 4) #x00)
  (gc-write8 (+ pa 5) #x02)
  nil)

(defun ios-ncd-ioctlv (ioctl in-cnt out-cnt vec-pa)
  "IOS_IOCTLV handler for /dev/net/ncd/manage"
  (declare (type u32 ioctl in-cnt out-cnt vec-pa))
  (let ((out0-pa (if (> out-cnt 0) (ipc-vec-ptr vec-pa in-cnt) 0))
        (out0-len (if (> out-cnt 0) (ipc-vec-len vec-pa in-cnt) 0)))
    (declare (type u32 out0-pa out0-len))
    (case ioctl
      (#x01                             ; NCD_LOCK_WIRELESS_DRIVER
       (setq *ios-ncd-lock-id* 1)
       (when (and (/= out0-pa 0) (>= out0-len 4))
         (gc-write32 out0-pa 1))
       +ipc-ok+)
      (#x02                             ; NCD_UNLOCK_WIRELESS_DRIVER
       (setq *ios-ncd-lock-id* 0)
       (when (and (/= out0-pa 0) (>= out0-len 4))
         (gc-write32 out0-pa 0))
       +ipc-ok+)
      (#x03                             ; NCD_READ_CONFIG
       (when (and (/= out0-pa 0) (> out0-len 0))
         (dotimes (i out0-len)
           (gc-write8 (+ out0-pa i) 0)))
       +ipc-ok+)
      (#x05                             ; NCD_GET_LINK_STATUS (0 = offline)
       (when (and (/= out0-pa 0) (>= out0-len 4))
         (gc-write32 out0-pa 0))
       +ipc-ok+)
      (#x06                             ; NCD_GET_WIRELESS_MAC_ADDRESS
       (cond ((and (/= out0-pa 0) (>= out0-len 6))
              (ncd-write-mac out0-pa))
             (t
              (when (and (/= out0-pa 0) (>= out0-len 4))
                (gc-write32 out0-pa 0))
              (when (> out-cnt 1)
                (let ((out1-pa (ipc-vec-ptr vec-pa (+ in-cnt 1)))
                      (out1-len (ipc-vec-len vec-pa (+ in-cnt 1))))
                  (declare (type u32 out1-pa out1-len))
                  (when (and (/= out1-pa 0) (>= out1-len 6))
                    (ncd-write-mac out1-pa))))))
       +ipc-ok+)
      (t
       (when (= (logand *ios-net-said* 1) 0)
         (setq *ios-net-said* (logior *ios-net-said* 1))
         (say 1 "wii: /dev/net/ncd/manage IOS_IOCTLV " (hex ioctl 4) " is not implemented"))
       +ipc-einval+))))

;;; ---- /dev/net/kd/request ---------------------------------------------------------------------

(defun ios-kd-ioctl (ioctl in-pa in-len out-pa out-len)
  "IOS_IOCTL handler for /dev/net/kd/request (WiiConnect24)"
  (declare (type u32 ioctl in-pa in-len out-pa out-len))
  (declare (ignore in-pa in-len))
  (case ioctl
    ((#x07 #x08 #x0F #x10 #x14 #x17 #x1C)
     (when (and (/= out-pa 0) (>= out-len 4))
       (gc-write32 out-pa 0))
     +ipc-ok+)
    (t
     (when (= (logand *ios-net-said* 2) 0)
       (setq *ios-net-said* (logior *ios-net-said* 2))
       (say 1 "wii: /dev/net/kd/request IOS_IOCTL " (hex ioctl 4) " is not implemented"))
     +ipc-einval+)))

;;; ---- /dev/net/ip/top -------------------------------------------------------------------------

(defun ios-so-ioctl (ioctl in-pa in-len out-pa out-len)
  "IOS_IOCTL handler for /dev/net/ip/top (offline socket stack)"
  (declare (type u32 ioctl in-pa in-len out-pa out-len))
  (declare (ignore in-pa in-len))
  (case ioctl
    (#x0F +ipc-ok+)                     ; SO_STARTUP
    (#x10 +ipc-ok+)                     ; SO_CLEANUP
    (#x14 0)                            ; SO_GETHOSTID (offline, no IP)
    (#x1F                               ; SO_GETINTERFACEOPT
     (when (and (/= out-pa 0) (> out-len 0))
       (dotimes (i out-len)
         (gc-write8 (+ out-pa i) 0)))
     +ipc-ok+)
    (t +so-enetdown+)))

(defun ios-so-ioctlv (ioctl in-cnt out-cnt vec-pa)
  "IOS_IOCTLV handler for /dev/net/ip/top (offline socket stack)"
  (declare (type u32 ioctl in-cnt out-cnt vec-pa))
  (case ioctl
    (#x0F +ipc-ok+)                     ; SO_STARTUP
    (#x10 +ipc-ok+)                     ; SO_CLEANUP
    (#x14 0)                            ; SO_GETHOSTID (offline, no IP)
    (#x1F                               ; SO_GETINTERFACEOPT
     (when (> out-cnt 0)
       (let ((out0-pa (ipc-vec-ptr vec-pa in-cnt))
             (out0-len (ipc-vec-len vec-pa in-cnt)))
         (declare (type u32 out0-pa out0-len))
         (when (and (/= out0-pa 0) (> out0-len 0))
           (dotimes (i out0-len)
             (gc-write8 (+ out0-pa i) 0)))))
     +ipc-ok+)
    (t +so-enetdown+)))

;;; ---- /dev/net/ssl ----------------------------------------------------------------------------

(defun ssl-ctx-valid-p (ctx)
  "true when CTX is an allocated /dev/net/ssl context ID (1..8)"
  (declare (type u32 ctx))
  (and (>= ctx 1)
       (<= ctx +ssl-max-ctx+)
       (/= (aref *ssl-ctx-used* (- ctx 1)) 0)))

(defun ssl-write-ret (out0-pa out0-len val)
  "write 32-bit SSL return code VAL into out0 when present and >= 4 bytes"
  (declare (type u32 out0-pa out0-len val))
  (when (and (/= out0-pa 0) (>= out0-len 4))
    (gc-write32 out0-pa val))
  +ipc-ok+)

(defun ssl-read-in0-u32 (in0-pa in0-len)
  "read 32-bit word from in0 when present and >= 4 bytes, else 0"
  (declare (type u32 in0-pa in0-len))
  (if (and (/= in0-pa 0) (>= in0-len 4))
      (gc-read32 in0-pa)
      0))

(defun ios-ssl-ioctlv (ioctl in-cnt out-cnt vec-pa)
  "IOS_IOCTLV handler for /dev/net/ssl (minimal offline HLE; live games UNVERIFIED)"
  (declare (type u32 ioctl in-cnt out-cnt vec-pa))
  (let ((in0-pa (if (> in-cnt 0) (ipc-vec-ptr vec-pa 0) 0))
        (in0-len (if (> in-cnt 0) (ipc-vec-len vec-pa 0) 0))
        (out0-pa (if (> out-cnt 0) (ipc-vec-ptr vec-pa in-cnt) 0))
        (out0-len (if (> out-cnt 0) (ipc-vec-len vec-pa in-cnt) 0)))
    (declare (type u32 in0-pa in0-len out0-pa out0-len))
    (case ioctl
      (#x01                             ; IOCTLV_SSL_NEW
       (let ((opt (ssl-read-in0-u32 in0-pa in0-len))
             (found 0))
         (declare (type u32 opt found))
         (dotimes (i +ssl-max-ctx+)
           (when (and (= found 0) (= (aref *ssl-ctx-used* i) 0))
             (setf (aref *ssl-ctx-used* i) 1
                   (aref *ssl-ctx-opt* i) opt)
             (setq found (+ i 1))))
         (ssl-write-ret out0-pa out0-len
                        (if (/= found 0) found +ssl-err-no-free-ctx+))))
      ((#x02 #x03 #x04 #x05)            ; CONNECT, DOHANDSHAKE, READ, WRITE (offline)
       (ssl-write-ret out0-pa out0-len +ssl-err-failed+))
      (#x06                             ; IOCTLV_SSL_SHUTDOWN
       (let ((ctx (ssl-read-in0-u32 in0-pa in0-len)))
         (declare (type u32 ctx))
         (cond ((ssl-ctx-valid-p ctx)
                (setf (aref *ssl-ctx-used* (- ctx 1)) 0
                      (aref *ssl-ctx-opt* (- ctx 1)) 0)
                (ssl-write-ret out0-pa out0-len 0))
               (t
                (ssl-write-ret out0-pa out0-len +ssl-err-id+)))))
      ((#x07 #x08 #x09 #x0A #x0B #x0C #x0D #x0E)
       ;; SETCLIENTCERT, SETCLIENTCERTDEFAULT, REMOVECLIENTCERT, SETROOTCA,
       ;; SETROOTCADEFAULT, DOHANDSHAKEEX, SETBUILTINROOTCA, SETBUILTINCLIENTCERT
       (let ((ctx (ssl-read-in0-u32 in0-pa in0-len)))
         (declare (type u32 ctx))
         (ssl-write-ret out0-pa out0-len
                        (if (ssl-ctx-valid-p ctx) 0 +ssl-err-id+))))
      (t
       (when (= (logand *ios-net-said* 4) 0)
         (setq *ios-net-said* (logior *ios-net-said* 4))
         (say 1 "wii: /dev/net/ssl IOS_IOCTLV " (hex ioctl 4) " is not implemented"))
       +ipc-einval+))))
