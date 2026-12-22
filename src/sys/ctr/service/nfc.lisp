;;;; nfc.lisp - nfc:u and nfc:m, Near-Field Communication / Amiibo service.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After 3dbrew ("NFC Services") and Azahar's core/hle/service/nfc/nfc.cpp
;;;; [AZAHAR] (unverified on a console):
;;;;
;;;;   * Full tag state machine: NotInitialized (0) -> NotScanning (1) ->
;;;;     Scanning (2) -> TagInRange (3) -> TagOutOfRange (4) -> TagDataLoaded (5).
;;;;   * Two real kernel events: TagInRangeEvent (#x0B) and
;;;;     TagOutOfRangeEvent (#x0C), signalled when a virtual tag is placed or
;;;;     removed via NFC-PLACE-TAG / NFC-REMOVE-TAG.
;;;;   * Virtual Amiibo tag info (7-byte UID), identification block, settings,
;;;;     config, and 216-byte (#xD8) AppData read/write persistence.
;;;;
;;;; Each body reads the request before it writes the reply over it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::nfc" :services ("nfc:u" "nfc:m") :commands ())

(defconstant +nfc-state-uninit+ 0)
(defconstant +nfc-state-idle+ 1)
(defconstant +nfc-state-scanning+ 2)
(defconstant +nfc-state-in-range+ 3)
(defconstant +nfc-state-out-of-range+ 4)
(defconstant +nfc-state-data-loaded+ 5)

(defconstant +nfc-comm-idle+ 1)
(defconstant +nfc-comm-init+ 2)
(defconstant +nfc-appdata-size+ 216)

(declaim (type u32 *nfc-tag-state* *nfc-comm-status* *nfc-in-range-event* *nfc-out-range-event*
               *nfc-access-id* *nfc-app-data-len*)
         (type u8 *nfc-tag-present*)
         (type (simple-array u8 (7)) *nfc-uid*)
         (type (simple-array u8 (216)) *nfc-app-data*))

(defparameter *nfc-tag-state* 0)
(defparameter *nfc-comm-status* 0)
(defparameter *nfc-in-range-event* 0)
(defparameter *nfc-out-range-event* 0)
(defparameter *nfc-access-id* 0)
(defparameter *nfc-app-data-len* 0)
(defparameter *nfc-tag-present* 0)
(defparameter *nfc-uid* (make-array 7 :element-type 'u8 :initial-element 0))
(defparameter *nfc-app-data* (make-array 216 :element-type 'u8 :initial-element 0))

(defun nfc-reset ()
  (setq *nfc-tag-state* +nfc-state-uninit+ *nfc-comm-status* 0
        *nfc-in-range-event* 0 *nfc-out-range-event* 0
        *nfc-access-id* 0 *nfc-app-data-len* 0 *nfc-tag-present* 0)
  (dotimes (i 7) (setf (aref *nfc-uid* i) 0))
  (dotimes (i +nfc-appdata-size+) (setf (aref *nfc-app-data* i) 0))
  nil)

(defun nfc-ensure-events ()
  (when (= *nfc-in-range-event* 0) (setq *nfc-in-range-event* (event-new 0)))
  (when (= *nfc-out-range-event* 0) (setq *nfc-out-range-event* (event-new 0)))
  nil)

(defun nfc-place-tag (u0 u1 u2 u3 u4 u5 u6)
  "place a virtual Amiibo tag with 7-byte UID; if scanning, transitions to TagInRange and signals event"
  (declare (type u32 u0 u1 u2 u3 u4 u5 u6))
  (setf (aref *nfc-uid* 0) (logand u0 #xFF) (aref *nfc-uid* 1) (logand u1 #xFF)
        (aref *nfc-uid* 2) (logand u2 #xFF) (aref *nfc-uid* 3) (logand u3 #xFF)
        (aref *nfc-uid* 4) (logand u4 #xFF) (aref *nfc-uid* 5) (logand u5 #xFF)
        (aref *nfc-uid* 6) (logand u6 #xFF)
        *nfc-tag-present* 1)
  (when (= *nfc-tag-state* +nfc-state-scanning+)
    (setq *nfc-tag-state* +nfc-state-in-range+)
    (unless (= *nfc-in-range-event* 0) (signal-obj *nfc-in-range-event*)))
  nil)

(defun nfc-remove-tag ()
  "remove the virtual Amiibo tag; if in range or loaded, transitions to TagOutOfRange and signals event"
  (setq *nfc-tag-present* 0)
  (when (or (= *nfc-tag-state* +nfc-state-in-range+) (= *nfc-tag-state* +nfc-state-data-loaded+))
    (setq *nfc-tag-state* +nfc-state-out-of-range+)
    (unless (= *nfc-out-range-event* 0) (signal-obj *nfc-out-range-event*)))
  nil)

(defun nfc-reply (normal translate)
  (declare (type u32 normal translate))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 +ok+)
  (dotimes (k (- normal 1)) (out (+ k 2) 0))
  nil)

(defun nfc-event-handle (which)
  "0: TagInRangeEvent, 1: TagOutOfRangeEvent"
  (declare (type u32 which))
  (nfc-ensure-events)
  (let ((h (copy-handle (if (= which 0) *nfc-in-range-event* *nfc-out-range-event*))))
    (declare (type u32 h))
    (if (= h 0) (ipc-error +r-out-of-handles+)
        (progn (nfc-reply 1 2) (out 2 0) (out 3 h))))
  nil)

(defun nfc-write-tag-info (normal)
  "write TagInfo struct starting at *CB* + 8: id_offset_size (u16=7), unk (u16=0), protocol (u8=0),
   tag_type (u8=2), pad (u16=0), uid[7] at byte offset 8"
  (declare (type u32 normal))
  (nfc-reply normal 0)
  (let ((base (+ *cb* 8)))
    (declare (type u32 base))
    (wr16 base 7)
    (wr8 (+ base 4) 0)
    (wr8 (+ base 5) 2)
    (dotimes (i 7) (wr8 (+ base 8 i) (aref *nfc-uid* i))))
  nil)

(defun nfc-store-appdata (ea size)
  (declare (type u32 ea size))
  (let ((n (min size +nfc-appdata-size+)))
    (declare (type u32 n))
    (unless (= ea 0)
      (dotimes (i n) (setf (aref *nfc-app-data* i) (rd8 (+ ea i)))))
    (setq *nfc-app-data-len* n))
  nil)

(defun nfc-run ()
  (case *ipc-cmd*
    (#x01 (nfc-ensure-events)                                                 ; Initialize
          (setq *nfc-tag-state* +nfc-state-idle+ *nfc-comm-status* +nfc-comm-idle+)
          (nfc-reply 1 0))
    (#x02 (setq *nfc-tag-state* +nfc-state-uninit+ *nfc-comm-status* 0)       ; Shutdown
          (nfc-reply 1 0))
    (#x03 (setq *nfc-comm-status* +nfc-comm-init+) (nfc-reply 1 0))           ; StartCommunication
    (#x04 (setq *nfc-comm-status* +nfc-comm-idle+) (nfc-reply 1 0))           ; StopCommunication
    (#x05 (if (= *nfc-tag-present* 1)                                         ; StartTagScanning
              (progn
                (setq *nfc-tag-state* +nfc-state-in-range+)
                (unless (= *nfc-in-range-event* 0) (signal-obj *nfc-in-range-event*)))
              (setq *nfc-tag-state* +nfc-state-scanning+))
          (nfc-reply 1 0))
    (#x06 (setq *nfc-tag-state* +nfc-state-idle+) (nfc-reply 1 0))            ; StopTagScanning
    (#x07 (if (or (= *nfc-tag-state* +nfc-state-in-range+)                    ; LoadAmiiboData
                  (= *nfc-tag-state* +nfc-state-data-loaded+))
              (progn (setq *nfc-tag-state* +nfc-state-data-loaded+) (nfc-reply 1 0))
              (ipc-error +r-invalid-state+)))
    (#x08 (setq *nfc-tag-state* +nfc-state-idle+) (nfc-reply 1 0))            ; ResetTagScanState
    (#x09 (nfc-reply 1 0))                                                    ; UpdateStoredAmiiboData
    (#x0B (nfc-event-handle 0))                                               ; GetTagInRangeEvent
    (#x0C (nfc-event-handle 1))                                               ; GetTagOutOfRangeEvent
    (#x0D (nfc-reply 2 0) (out 2 *nfc-tag-state*))                            ; GetTagState
    (#x0F (nfc-reply 2 0) (out 2 *nfc-comm-status*))                          ; CommunicationGetStatus
    (#x10 (nfc-write-tag-info 26))                                            ; GetTagInfo2
    (#x11 (nfc-write-tag-info 12))                                            ; GetTagInfo
    (#x12 (nfc-reply 2 0))                                                    ; CommunicationGetResult
    (#x13 (setq *nfc-access-id* (in 1)) (nfc-reply 1 0))                      ; OpenAppData
    (#x14 (setq *nfc-access-id* (in 1))                                       ; InitializeWriteAppData
          (nfc-store-appdata (in 16) (in 2))
          (nfc-reply 1 0))
    (#x15 (let ((sz (min (in 1) +nfc-appdata-size+)) (to (receive-buffer 0))) ; ReadAppData
            (declare (type u32 sz to))
            (unless (= to 0)
              (dotimes (i sz) (wr8 (+ to i) (aref *nfc-app-data* i))))
            (nfc-reply 1 2)
            (out 2 (logior (ash sz 14) 2))
            (out 3 to)))
    (#x16 (nfc-store-appdata (in 11) (in 1)) (nfc-reply 1 0))                 ; WriteAppData
    (#x17 (nfc-reply 43 0))                                                   ; GetAmiiboSettings
    (#x18 (nfc-reply 17 0) (wr8 (+ *cb* 8) 2))                                ; GetAmiiboConfig
    (#x19 (nfc-reply 16 0))                                                   ; GetAppDataInitStruct
    (#x1B (nfc-reply 15 0))                                                   ; GetIdentificationBlock
    (t (ipc-unknown (iface-of "xspe::ctr::nfc") *ipc-cmd*)))
  nil)

(defun ipc-nfc () (nfc-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x02 #x03 #x04 #x05 #x06 #x07 #x08 #x09 #x0B #x0C #x0D #x0F
               #x10 #x11 #x12 #x13 #x14 #x15 #x16 #x17 #x18 #x19 #x1B))
    (ctr-body-add "xspe::ctr::nfc" c 'ipc-nfc)))
