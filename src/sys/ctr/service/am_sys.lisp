;;;; am_sys.lisp - am:u, am:sys & am:net, 3DS Application/Title Manager services.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After 3dbrew ("AM Services"), libctru's am.h, and Azahar's
;;;; core/hle/service/am/am.cpp [AZAHAR] (unverified on a console):
;;;;
;;;;   * Complements am:app (am.lisp, DLC queries) with the full title/ticket
;;;;     database, device ID, external title DB, and CIA install lifecycle
;;;;     services exposed on am:u, am:sys, and am:net.
;;;;   * Maintains a 16-entry installed title table (media, title ID, size,
;;;;     version) seeded with a default system/user title and supporting
;;;;     deletion and CIA installation commit.
;;;;
;;;; Each body reads the request before it writes the reply over it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::am-sys" :services ("am:u" "am:sys" "am:net") :commands ())

(declaim (type (simple-array u32 (16)) *ams-tid-lo* *ams-tid-hi* *ams-media* *ams-ver* *ams-size*)
         (type u32 *ams-count* *ams-ext-db-init* *ams-cia-active* *ams-device-id*))

(defparameter *ams-tid-lo* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *ams-tid-hi* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *ams-media* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *ams-ver* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *ams-size* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *ams-count* 0)
(defparameter *ams-ext-db-init* 1)
(defparameter *ams-cia-active* 0)
(defparameter *ams-device-id* #x58535045)

(defun am-sys-reset ()
  (dotimes (i 16)
    (setf (aref *ams-tid-lo* i) 0
          (aref *ams-tid-hi* i) 0
          (aref *ams-media* i) 0
          (aref *ams-ver* i) 0
          (aref *ams-size* i) 0))
  ;; Seed 1 SDMC title so GetTitleCount/GetTitleList/GetTitleInfo exercise live entries
  (setf (aref *ams-tid-lo* 0) #x00030800
        (aref *ams-tid-hi* 0) #x00040000
        (aref *ams-media* 0) 1          ; MEDIATYPE_SD
        (aref *ams-ver* 0) #x0400
        (aref *ams-size* 0) #x00100000)
  (setq *ams-count* 1
        *ams-ext-db-init* 1
        *ams-cia-active* 0
        *ams-device-id* #x58535045)
  nil)

(defun am-sys-reply (normal translate)
  (declare (type u32 normal translate))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 +ok+)
  (dotimes (k (- normal 1)) (out (+ k 2) 0))
  nil)

(defun am-sys-count-media (media)
  (declare (type u32 media))
  (let ((n 0))
    (declare (type u32 n))
    (dotimes (i *ams-count*)
      (when (= (aref *ams-media* i) media)
        (setq n (+ n 1))))
    n))

(defun am-sys-cmd-list ()
  ;; GetTitleList (#x02): (in 1)=max_count, (in 2)=media, (in 3)=desc, (in 4)=out_ea -> (out 2)=written
  (let ((want (min (in 1) 16))
        (media (in 2))
        (ea (in 4))
        (written 0))
    (declare (type u32 want media ea written))
    (dotimes (i *ams-count*)
      (when (and (< written want) (= (aref *ams-media* i) media))
        (unless (= ea 0)
          (wr32 (+ ea (* written 8)) (aref *ams-tid-lo* i))
          (wr32 (+ ea (* written 8) 4) (aref *ams-tid-hi* i)))
        (setq written (+ written 1))))
    (am-sys-reply 2 0)
    (out 2 written))
  nil)

(defun am-sys-cmd-info ()
  ;; GetTitleInfo (#x03): (in 1)=media, (in 2)=count, (in 4)=tids_ea, (in 6)=infos_ea
  ;; Each AM_TitleEntry is 24 bytes: u64 tid, u64 size, u16 version, u16 pad, u32 type
  (let ((count (min (in 2) 16))
        (tids-ea (in 4))
        (infos-ea (in 6)))
    (declare (type u32 count tids-ea infos-ea))
    (unless (or (= tids-ea 0) (= infos-ea 0))
      (dotimes (k count)
        (let ((tlo (rd32 (+ tids-ea (* k 8))))
              (thi (rd32 (+ tids-ea (* k 8) 4)))
              (dst (+ infos-ea (* k 24)))
              (sz 0)
              (ver 0))
          (declare (type u32 tlo thi dst sz ver))
          (dotimes (i *ams-count*)
            (when (and (= (aref *ams-tid-lo* i) tlo) (= (aref *ams-tid-hi* i) thi))
              (setq sz (aref *ams-size* i) ver (aref *ams-ver* i))))
          (host-mem-zero dst 24)
          (wr32 dst tlo) (wr32 (+ dst 4) thi)
          (wr32 (+ dst 8) sz) (wr32 (+ dst 12) 0)
          (wr16 (+ dst 16) ver))))
    (am-sys-reply 1 0))
  nil)

(defun am-sys-cmd-delete ()
  ;; DeleteUserTitle (#x04): (in 1)=media, (in 2)=tid_lo, (in 3)=tid_hi
  (let ((media (in 1)) (tlo (in 2)) (thi (in 3)) (done 0))
    (declare (type u32 media tlo thi done))
    (dotimes (i *ams-count*)
      (when (and (= done 0)
                 (< i *ams-count*)
                 (= (aref *ams-media* i) media)
                 (= (aref *ams-tid-lo* i) tlo)
                 (= (aref *ams-tid-hi* i) thi))
        (let ((last (- *ams-count* 1)))
          (declare (type u32 last))
          (setf (aref *ams-tid-lo* i) (aref *ams-tid-lo* last)
                (aref *ams-tid-hi* i) (aref *ams-tid-hi* last)
                (aref *ams-media* i) (aref *ams-media* last)
                (aref *ams-ver* i) (aref *ams-ver* last)
                (aref *ams-size* i) (aref *ams-size* last))
          (setq *ams-count* last done 1))))
    (am-sys-reply 1 0))
  nil)

(defun am-sys-cmd-ticket-list ()
  ;; GetTicketList (#x09): (in 1)=max_count, (in 2)=offset, (in 3)=desc, (in 4)=out_ea -> (out 2)=written
  (let ((want (min (in 1) 16))
        (offset (in 2))
        (ea (in 4))
        (written 0))
    (declare (type u32 want offset ea written))
    (loop for i from offset below *ams-count*
          while (< written want)
          do (unless (= ea 0)
               (wr32 (+ ea (* written 8)) (aref *ams-tid-lo* i))
               (wr32 (+ ea (* written 8) 4) (aref *ams-tid-hi* i)))
             (setq written (+ written 1)))
    (am-sys-reply 2 0)
    (out 2 written))
  nil)

(defun am-sys-run ()
  (case *ipc-cmd*
    (#x01 (let ((n (am-sys-count-media (in 1))))              ; GetTitleCount
            (declare (type u32 n))
            (am-sys-reply 2 0)
            (out 2 n)))
    (#x02 (am-sys-cmd-list))                                  ; GetTitleList
    (#x03 (am-sys-cmd-info))                                  ; GetTitleInfo
    (#x04 (am-sys-cmd-delete))                                ; DeleteUserTitle
    (#x05 (am-sys-reply 5 0)                                  ; GetTitleProductCode ("CTR-P-XSPE")
          (out 2 #x2D525443) (out 3 #x53582D50) (out 4 #x00004550) (out 5 0))
    (#x06 (let ((tlo (in 2)))                                 ; GetTitleExtDataId
            (declare (type u32 tlo))
            (am-sys-reply 3 0)
            (out 2 tlo)
            (out 3 #x00040000)))
    (#x07 (am-sys-reply 1 0))                                 ; DeleteTicket
    (#x08 (am-sys-reply 2 0) (out 2 *ams-count*))             ; GetTicketCount
    (#x09 (am-sys-cmd-ticket-list))                           ; GetTicketList
    (#x0A (am-sys-reply 2 0) (out 2 *ams-device-id*))         ; GetDeviceID
    (#x0B (am-sys-reply 2 0) (out 2 0))                       ; GetPendingTitleCount
    (#x0C (am-sys-reply 2 0) (out 2 0))                       ; GetPendingTitleList
    (#x0D (am-sys-reply 1 0))                                 ; DeletePendingTitle
    (#x13 (am-sys-reply 2 0) (out 2 0))                       ; NeedsCleanup
    (#x14 (am-sys-reply 1 0))                                 ; DoCleanup
    (#x15 (am-sys-reply 1 0))                                 ; DeleteAllDemoLaunchInfos
    (#x16 (am-sys-reply 1 0))                                 ; DeleteAllTemporaryTitles
    (#x17 (am-sys-reply 1 0))                                 ; DeleteAllExpiredTitles
    (#x18 (setq *ams-ext-db-init* 1) (am-sys-reply 1 0))      ; InitializeExternalTitleDatabase
    (#x19 (am-sys-reply 2 0) (out 2 *ams-ext-db-init*))       ; QueryAvailableTitleDatabase
    (#x23 (am-sys-reply 5 0)                                  ; GetTWLPartitionInfo
          (out 2 #x08000000) (out 3 0) (out 4 #x04000000) (out 5 0))
    (#x402 (setq *ams-cia-active* 1) (am-sys-reply 1 0))      ; StartCiaInstall
    (#x404 (setq *ams-cia-active* 0) (am-sys-reply 1 0))      ; CancelCIAInstall
    (#x405 (setq *ams-cia-active* 0) (am-sys-reply 1 0))      ; FinishCIAInstall
    (t (ipc-unknown (iface-of "xspe::ctr::am-sys") *ipc-cmd*)))
  nil)

(defun ipc-am-sys () (am-sys-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x02 #x03 #x04 #x05 #x06 #x07 #x08 #x09 #x0A #x0B #x0C #x0D
               #x13 #x14 #x15 #x16 #x17 #x18 #x19 #x23 #x402 #x404 #x405))
    (ctr-body-add "xspe::ctr::am-sys" c 'ipc-am-sys)))
