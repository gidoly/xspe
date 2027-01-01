;;;; nfc.lisp - nfc:u and nfc:m, the NFC tag and application-area service.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After 3DBrew's NFC Services specification and libctru's nfc.c (unverified
;;;; on hardware): manages the NFC hardware lifecycle (Initialize, Shutdown,
;;;; Start/StopCommunication), tag detection (Start/StopTagScanning,
;;;; GetTagInRangeEvent, GetTagOutOfRangeEvent, GetTagState, GetTagInfo,
;;;; GetTagInfo2), tag data loading (LoadAmiiboData, ResetTagScanState,
;;;; UpdateStoredAmiiboData), and the 216-byte application data area
;;;; (OpenApplicationArea, InitializeWriteAppData, ReadApplicationArea,
;;;; WriteApplicationArea, Format).
;;;;
;;;; With no host NFC reader attached, tag detection stays in Scanning (2)
;;;; until a tag is presented via NFC-INSERT-TAG (for tests or host loaders),
;;;; transitioning cleanly through TagInRange (3), DataLoaded (5), and
;;;; TagOutOfRange (4).

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::nfc" :services ("nfc:u" "nfc:m") :commands ())

(defconstant +nfc-state-uninit+ 0)
(defconstant +nfc-state-not-scanning+ 1)
(defconstant +nfc-state-scanning+ 2)
(defconstant +nfc-state-in-range+ 3)
(defconstant +nfc-state-out-of-range+ 4)
(defconstant +nfc-state-data-loaded+ 5)

(defconstant +nfc-comm-uninit+ 0)
(defconstant +nfc-comm-idle+ 1)
(defconstant +nfc-comm-connected+ 2)

(defconstant +nfc-app-area-size+ #xD8)

;; NFC result codes (module 117 / #x75, after 3DBrew / Azahar)
(defconstant +nfc-err-invalid-state+ #xC8A17600)
(defconstant +nfc-err-no-tag+ #xC8A17608)
(defconstant +nfc-err-app-area-not-init+ #xC8A17628)
(defconstant +nfc-err-app-area-mismatch+ #xC8A1762C)

(declaim (type u32 *nfc-state* *nfc-comm* *nfc-tag-present* *nfc-app-init* *nfc-app-open*
               *nfc-app-id* *nfc-in-range-ev* *nfc-out-of-range-ev*)
         (type (simple-array u8 (7)) *nfc-uid*)
         (type (simple-array u8 (216)) *nfc-app-data*))
(defparameter *nfc-state* 0)
(defparameter *nfc-comm* 0)
(defparameter *nfc-tag-present* 0)
(defparameter *nfc-app-init* 0)
(defparameter *nfc-app-open* 0)
(defparameter *nfc-app-id* 0)
(defparameter *nfc-in-range-ev* 0)
(defparameter *nfc-out-of-range-ev* 0)
(defparameter *nfc-uid* (make-array 7 :element-type 'u8 :initial-element 0))
(defparameter *nfc-app-data* (make-array 216 :element-type 'u8 :initial-element 0))

(defun nfc-default-uid ()
  (setf (aref *nfc-uid* 0) #x04 (aref *nfc-uid* 1) #x11 (aref *nfc-uid* 2) #x22
        (aref *nfc-uid* 3) #x33 (aref *nfc-uid* 4) #x44 (aref *nfc-uid* 5) #x55
        (aref *nfc-uid* 6) #x66)
  nil)

(defun nfc-reset ()
  (setq *nfc-state* +nfc-state-uninit+ *nfc-comm* +nfc-comm-uninit+ *nfc-tag-present* 0
        *nfc-app-init* 0 *nfc-app-open* 0 *nfc-app-id* 0 *nfc-in-range-ev* 0
        *nfc-out-of-range-ev* 0)
  (nfc-default-uid)
  (dotimes (i +nfc-app-area-size+) (setf (aref *nfc-app-data* i) 0))
  nil)

(defun nfc-ensure-events ()
  (when (= *nfc-in-range-ev* 0) (setq *nfc-in-range-ev* (event-new 0)))
  (when (= *nfc-out-of-range-ev* 0) (setq *nfc-out-of-range-ev* (event-new 0)))
  nil)

(defun nfc-insert-tag ()
  "present a virtual NFC tag: if scanning, transitions to TagInRange and signals the event"
  (setq *nfc-tag-present* 1)
  (when (= *nfc-state* +nfc-state-scanning+)
    (setq *nfc-state* +nfc-state-in-range+)
    (signal-obj *nfc-in-range-ev*))
  nil)

(defun nfc-remove-tag ()
  "remove the virtual NFC tag: if in range or loaded, transitions to TagOutOfRange"
  (setq *nfc-tag-present* 0 *nfc-app-open* 0)
  (when (or (= *nfc-state* +nfc-state-in-range+) (= *nfc-state* +nfc-state-data-loaded+))
    (setq *nfc-state* +nfc-state-out-of-range+)
    (signal-obj *nfc-out-of-range-ev*))
  nil)

(defun nfc-reply (normal translate res)
  "write an NFC reply header with RESULT and zero the remaining NORMAL words"
  (declare (type u32 normal translate res))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 res)
  (dotimes (k (1- normal)) (out (+ k 2) 0))
  nil)

(defun nfc-write-tag-info (base)
  "write 44-byte NFC_TagInfo at BASE: id_offset_size (7), protocol (1), tag_type (2), 7-byte UID at +0x04"
  (declare (type u32 base))
  (guest-zero base 44)
  (wr16 base 7)
  (wr8 (+ base 2) 1)
  (wr8 (+ base 3) 2)
  (dotimes (i 7) (wr8 (+ base 4 i) (aref *nfc-uid* i)))
  nil)

(defun nfc-in-buffer-addr ()
  "address of the first static/mapped input buffer in the current IPC request, or 0"
  (let* ((hdr (in 0)) (w (+ 1 (logand (ash hdr -6) #x3F))) (end (+ w (logand hdr #x3F)))
         (addr 0))
    (declare (type u32 hdr w end addr))
    (loop while (and (< (1+ w) end) (= addr 0))
          do (let ((d (in w)))
               (declare (type u32 d))
               (cond ((= (logand d #x3F) #x20) (setq w (+ w 2)))
                     ((= (logand d #xF) 0) (setq w (+ w 2 (ash d -26))))
                     ((or (= (logand d #xF) 2) (/= (logand d #x8) 0))
                      (setq addr (in (1+ w))))
                     (t (setq w (+ w 2))))))
    addr))

(defun nfc-cmd-start-scan ()
  (if (= *nfc-state* +nfc-state-uninit+)
      (nfc-reply 1 0 +nfc-err-invalid-state+)
      (progn
        (if (= *nfc-tag-present* 1)
            (progn (setq *nfc-state* +nfc-state-in-range+) (signal-obj *nfc-in-range-ev*))
            (setq *nfc-state* +nfc-state-scanning+))
        (nfc-reply 1 0 +ok+)))
  nil)

(defun nfc-run ()
  (case *ipc-cmd*
    (#x01                                               ; Initialize(u8 op_type)
     (nfc-ensure-events)
     (setq *nfc-state* +nfc-state-not-scanning+ *nfc-comm* +nfc-comm-idle+ *nfc-app-open* 0)
     (nfc-reply 1 0 +ok+))
    (#x02                                               ; Shutdown(u8 op_type)
     (setq *nfc-state* +nfc-state-uninit+ *nfc-comm* +nfc-comm-uninit+ *nfc-app-open* 0)
     (nfc-reply 1 0 +ok+))
    (#x03                                               ; StartCommunication()
     (if (= *nfc-state* +nfc-state-uninit+)
         (nfc-reply 1 0 +nfc-err-invalid-state+)
         (progn (setq *nfc-comm* +nfc-comm-connected+) (nfc-reply 1 0 +ok+))))
    (#x04                                               ; StopCommunication()
     (if (= *nfc-state* +nfc-state-uninit+)
         (nfc-reply 1 0 +nfc-err-invalid-state+)
         (progn (setq *nfc-comm* +nfc-comm-idle+) (nfc-reply 1 0 +ok+))))
    ((#x05 #x1F)                                        ; StartTagScanning / StartOtherTagScanning
     (nfc-cmd-start-scan))
    (#x06                                               ; StopTagScanning()
     (if (= *nfc-state* +nfc-state-uninit+)
         (nfc-reply 1 0 +nfc-err-invalid-state+)
         (progn (setq *nfc-state* +nfc-state-not-scanning+ *nfc-app-open* 0) (nfc-reply 1 0 +ok+))))
    (#x07                                               ; LoadAmiiboData()
     (cond ((or (= *nfc-state* +nfc-state-in-range+) (= *nfc-state* +nfc-state-data-loaded+))
            (setq *nfc-state* +nfc-state-data-loaded+)
            (nfc-reply 1 0 +ok+))
           ((= *nfc-state* +nfc-state-scanning+) (nfc-reply 1 0 +nfc-err-no-tag+))
           (t (nfc-reply 1 0 +nfc-err-invalid-state+))))
    (#x08                                               ; ResetTagScanState()
     (if (= *nfc-state* +nfc-state-uninit+)
         (nfc-reply 1 0 +nfc-err-invalid-state+)
         (progn
           (setq *nfc-app-open* 0
                 *nfc-state* (if (= *nfc-tag-present* 1) +nfc-state-in-range+ +nfc-state-scanning+))
           (nfc-reply 1 0 +ok+))))
    (#x09                                               ; UpdateStoredAmiiboData()
     (if (= *nfc-state* +nfc-state-data-loaded+)
         (nfc-reply 1 0 +ok+)
         (nfc-reply 1 0 +nfc-err-invalid-state+)))
    (#x0B                                               ; GetTagInRangeEvent()
     (nfc-ensure-events)
     (let ((h (copy-handle *nfc-in-range-ev*)))
       (declare (type u32 h))
       (if (= h 0)
           (nfc-reply 1 0 +r-out-of-handles+)
           (progn (nfc-reply 1 2 +ok+) (out 2 0) (out 3 h)))))
    (#x0C                                               ; GetTagOutOfRangeEvent()
     (nfc-ensure-events)
     (let ((h (copy-handle *nfc-out-of-range-ev*)))
       (declare (type u32 h))
       (if (= h 0)
           (nfc-reply 1 0 +r-out-of-handles+)
           (progn (nfc-reply 1 2 +ok+) (out 2 0) (out 3 h)))))
    (#x0D                                               ; GetTagState()
     (nfc-reply 2 0 +ok+) (out 2 *nfc-state*))
    (#x0F                                               ; CommunicationGetStatus()
     (nfc-reply 2 0 +ok+) (out 2 *nfc-comm*))
    (#x10                                               ; GetTagInfo2() -> 100 bytes (25 words)
     (if (or (= *nfc-state* +nfc-state-in-range+) (= *nfc-state* +nfc-state-data-loaded+))
         (progn (nfc-reply 26 0 +ok+) (nfc-write-tag-info (+ *cb* 8)))
         (nfc-reply 1 0 +nfc-err-invalid-state+)))
    (#x11                                               ; GetTagInfo() -> 44 bytes (11 words)
     (if (or (= *nfc-state* +nfc-state-in-range+) (= *nfc-state* +nfc-state-data-loaded+))
         (progn (nfc-reply 12 0 +ok+) (nfc-write-tag-info (+ *cb* 8)))
         (nfc-reply 1 0 +nfc-err-invalid-state+)))
    (#x12                                               ; CommunicationGetResult()
     (nfc-reply 2 0 +ok+) (out 2 0))
    (#x13                                               ; OpenApplicationArea(u32 access_id)
     (let ((access-id (in 1)))
       (declare (type u32 access-id))
       (cond ((/= *nfc-state* +nfc-state-data-loaded+) (nfc-reply 1 0 +nfc-err-invalid-state+))
             ((= *nfc-app-init* 0) (nfc-reply 1 0 +nfc-err-app-area-not-init+))
             ((/= access-id *nfc-app-id*) (nfc-reply 1 0 +nfc-err-app-area-mismatch+))
             (t (setq *nfc-app-open* 1) (nfc-reply 1 0 +ok+)))))
    (#x14                                               ; InitializeWriteAppData(access_id, size, ..., buf)
     (let ((access-id (in 1)) (size (min (in 2) +nfc-app-area-size+)) (ea (nfc-in-buffer-addr)))
       (declare (type u32 access-id size ea))
       (if (/= *nfc-state* +nfc-state-data-loaded+)
           (nfc-reply 1 0 +nfc-err-invalid-state+)
           (progn
             (dotimes (i +nfc-app-area-size+) (setf (aref *nfc-app-data* i) 0))
             (when (/= ea 0) (dotimes (i size) (setf (aref *nfc-app-data* i) (rd8 (+ ea i)))))
             (setq *nfc-app-init* 1 *nfc-app-open* 1 *nfc-app-id* access-id)
             (nfc-reply 1 0 +ok+)))))
    (#x15                                               ; ReadApplicationArea(u32 size) -> static receive buf 0
     (let* ((want (min (in 1) +nfc-app-area-size+)) (to (receive-buffer 0))
            (n (if (= to 0) 0 (min want (receive-size 0)))))
       (declare (type u32 want to n))
       (cond ((or (/= *nfc-state* +nfc-state-data-loaded+) (= *nfc-app-open* 0))
              (nfc-reply 1 0 +nfc-err-invalid-state+))
             ((= to 0) (nfc-reply 1 0 +r-invalid-address+))
             (t (dotimes (i n) (wr8 (+ to i) (aref *nfc-app-data* i)))
                (nfc-reply 1 2 +ok+)
                (out 2 (logior (ash n 14) 2))
                (out 3 to)))))
    (#x16                                               ; WriteApplicationArea(size, ..., buf)
     (let ((size (min (in 1) +nfc-app-area-size+)) (ea (nfc-in-buffer-addr)))
       (declare (type u32 size ea))
       (cond ((or (/= *nfc-state* +nfc-state-data-loaded+) (= *nfc-app-open* 0))
              (nfc-reply 1 0 +nfc-err-invalid-state+))
             ((= ea 0) (nfc-reply 1 0 +r-invalid-address+))
             (t (dotimes (i size) (setf (aref *nfc-app-data* i) (rd8 (+ ea i))))
                (nfc-reply 1 0 +ok+)))))
    (#x17                                               ; GetAmiiboSettings() -> 168 bytes (42 words)
     (if (= *nfc-state* +nfc-state-data-loaded+)
         (progn (nfc-reply 43 0 +ok+) (put-literal-16 (+ *cb* 8 #x64)))
         (nfc-reply 1 0 +nfc-err-invalid-state+)))
    (#x18                                               ; GetAmiiboConfig() -> 64 bytes (16 words)
     (if (= *nfc-state* +nfc-state-data-loaded+)
         (progn
           (nfc-reply 17 0 +ok+)
           (wr8 (+ *cb* 8 #x0E) +nfc-app-area-size+))
         (nfc-reply 1 0 +nfc-err-invalid-state+)))
    (#x1B                                               ; GetIdentificationBlock() -> 56 bytes (14 words)
     (if (= *nfc-state* +nfc-state-data-loaded+)
         (nfc-reply 15 0 +ok+)
         (nfc-reply 1 0 +nfc-err-invalid-state+)))
    (#x404                                              ; nfc:m Format()
     (if (= *nfc-state* +nfc-state-data-loaded+)
         (progn
           (setq *nfc-app-init* 0 *nfc-app-open* 0 *nfc-app-id* 0)
           (dotimes (i +nfc-app-area-size+) (setf (aref *nfc-app-data* i) 0))
           (nfc-reply 1 0 +ok+))
         (nfc-reply 1 0 +nfc-err-invalid-state+)))
    (t (ipc-unknown (iface-of "xspe::ctr::nfc") *ipc-cmd*)))
  nil)

(defun ipc-nfc () (nfc-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x02 #x03 #x04 #x05 #x06 #x07 #x08 #x09 #x0B #x0C #x0D #x0F
               #x10 #x11 #x12 #x13 #x14 #x15 #x16 #x17 #x18 #x1B #x1F #x404))
    (ctr-body-add "xspe::ctr::nfc" c 'ipc-nfc)))
