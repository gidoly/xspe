;;;; news.lisp - news:u and news:s, Home Menu Notifications service (in-memory store).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After 3dbrew ("NEWS Services") and Azahar's core/hle/service/news/news.cpp
;;;; [AZAHAR] (unverified on a console):
;;;;
;;;;   * In-memory notification database (8 slots, each with 96-byte header,
;;;;     256-byte message, and 128-byte image) plus 16-byte DB header and
;;;;     automatic-sync flag.
;;;;   * news:u exposes AddNotification (#x01) for commercial games to post
;;;;     Home Menu notifications; news:s exposes GetTotalNotifications (#x05),
;;;;     Set/Get DB header (#x06/#x0A), Set/Get Notification Header/Message/Image
;;;;     (#x07-#x09, #x0B-#x0D), ResetNotifications (#x0E), and
;;;;     Get/SetAutomaticSyncFlag (#x13/#x14).
;;;;
;;;; Each body reads the request before it writes the reply over it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::news" :services ("news:u" "news:s") :commands ())

(defconstant +news-max-slots+ 8)
(defconstant +news-hdr-cap+ 96)
(defconstant +news-msg-cap+ 256)
(defconstant +news-img-cap+ 128)
(defconstant +news-db-hdr-cap+ 16)

(declaim (type u32 *news-count* *news-db-hdr-len* *news-auto-sync*)
         (type (simple-array u32 (8)) *news-hdr-len* *news-msg-len* *news-img-len*)
         (type (simple-array u8 (16)) *news-db-hdr*)
         (type (simple-array u8 (768)) *news-hdr-data*)
         (type (simple-array u8 (2048)) *news-msg-data*)
         (type (simple-array u8 (1024)) *news-img-data*))

(defparameter *news-count* 0)
(defparameter *news-db-hdr-len* 0)
(defparameter *news-auto-sync* 1)
(defparameter *news-hdr-len* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *news-msg-len* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *news-img-len* (make-array 8 :element-type 'u32 :initial-element 0))
(defparameter *news-db-hdr* (make-array 16 :element-type 'u8 :initial-element 0))
(defparameter *news-hdr-data* (make-array 768 :element-type 'u8 :initial-element 0))
(defparameter *news-msg-data* (make-array 2048 :element-type 'u8 :initial-element 0))
(defparameter *news-img-data* (make-array 1024 :element-type 'u8 :initial-element 0))

(defun news-clear-all ()
  (setq *news-count* 0)
  (dotimes (i +news-max-slots+)
    (setf (aref *news-hdr-len* i) 0 (aref *news-msg-len* i) 0 (aref *news-img-len* i) 0))
  (dotimes (i 768) (setf (aref *news-hdr-data* i) 0))
  (dotimes (i 2048) (setf (aref *news-msg-data* i) 0))
  (dotimes (i 1024) (setf (aref *news-img-data* i) 0))
  nil)

(defun news-reset ()
  (news-clear-all)
  (setq *news-db-hdr-len* 0 *news-auto-sync* 1)
  (dotimes (i +news-db-hdr-cap+) (setf (aref *news-db-hdr* i) 0))
  nil)

(defun news-reply (normal translate)
  (declare (type u32 normal translate))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 +ok+)
  (dotimes (k (- normal 1)) (out (+ k 2) 0))
  nil)

(defun news-store-hdr (idx ea sz)
  (declare (type u32 idx ea sz))
  (let ((n (min sz +news-hdr-cap+)) (base (* idx +news-hdr-cap+)))
    (declare (type u32 n base))
    (unless (= ea 0)
      (dotimes (i n) (setf (aref *news-hdr-data* (+ base i)) (rd8 (+ ea i)))))
    (setf (aref *news-hdr-len* idx) n))
  nil)

(defun news-store-msg (idx ea sz)
  (declare (type u32 idx ea sz))
  (let ((n (min sz +news-msg-cap+)) (base (* idx +news-msg-cap+)))
    (declare (type u32 n base))
    (unless (= ea 0)
      (dotimes (i n) (setf (aref *news-msg-data* (+ base i)) (rd8 (+ ea i)))))
    (setf (aref *news-msg-len* idx) n))
  nil)

(defun news-store-img (idx ea sz)
  (declare (type u32 idx ea sz))
  (let ((n (min sz +news-img-cap+)) (base (* idx +news-img-cap+)))
    (declare (type u32 n base))
    (unless (= ea 0)
      (dotimes (i n) (setf (aref *news-img-data* (+ base i)) (rd8 (+ ea i)))))
    (setf (aref *news-img-len* idx) n))
  nil)

(defun news-load-hdr (idx ea sz)
  (declare (type u32 idx ea sz))
  (let ((n (min sz (aref *news-hdr-len* idx))) (base (* idx +news-hdr-cap+)))
    (declare (type u32 n base))
    (unless (= ea 0)
      (dotimes (i n) (wr8 (+ ea i) (aref *news-hdr-data* (+ base i)))))
    n))

(defun news-load-msg (idx ea sz)
  (declare (type u32 idx ea sz))
  (let ((n (min sz (aref *news-msg-len* idx))) (base (* idx +news-msg-cap+)))
    (declare (type u32 n base))
    (unless (= ea 0)
      (dotimes (i n) (wr8 (+ ea i) (aref *news-msg-data* (+ base i)))))
    n))

(defun news-load-img (idx ea sz)
  (declare (type u32 idx ea sz))
  (let ((n (min sz (aref *news-img-len* idx))) (base (* idx +news-img-cap+)))
    (declare (type u32 n base))
    (unless (= ea 0)
      (dotimes (i n) (wr8 (+ ea i) (aref *news-img-data* (+ base i)))))
    n))

(defun news-cmd-add ()
  ;; AddNotification: (in 1)=hdr_sz, (in 2)=msg_sz, (in 3)=img_sz,
  ;; (in 5)=hdr_ea, (in 7)=msg_ea, (in 9)=img_ea
  (let ((hsz (in 1)) (msz (in 2)) (isz (in 3))
        (hea (in 5)) (mea (in 7)) (iea (in 9)))
    (declare (type u32 hsz msz isz hea mea iea))
    (if (>= *news-count* +news-max-slots+)
        (ipc-error +r-out-of-memory+)
        (let ((idx *news-count*))
          (declare (type u32 idx))
          (news-store-hdr idx hea hsz)
          (news-store-msg idx mea msz)
          (news-store-img idx iea isz)
          (setq *news-count* (+ *news-count* 1))
          (news-reply 1 0))))
  nil)

(defun news-cmd-set-db-hdr ()
  ;; SetNewsDBHeader: (in 1)=size, (in 2)=desc, (in 3)=ea
  (let ((n (min (in 1) +news-db-hdr-cap+)) (ea (in 3)))
    (declare (type u32 n ea))
    (unless (= ea 0)
      (dotimes (i n) (setf (aref *news-db-hdr* i) (rd8 (+ ea i)))))
    (setq *news-db-hdr-len* n)
    (news-reply 1 0))
  nil)

(defun news-cmd-get-db-hdr ()
  ;; GetNewsDBHeader: (in 1)=size, (in 2)=desc, (in 3)=ea -> (ok, copied)
  (let ((n (min (in 1) *news-db-hdr-len*)) (ea (in 3)))
    (declare (type u32 n ea))
    (unless (= ea 0)
      (dotimes (i n) (wr8 (+ ea i) (aref *news-db-hdr* i))))
    (news-reply 2 0)
    (out 2 n))
  nil)

(defun news-cmd-set-item (kind)
  ;; kind 0=header, 1=message, 2=image; (in 1)=index, (in 2)=size, (in 3)=desc, (in 4)=ea
  (declare (type u32 kind))
  (let ((idx (in 1)) (sz (in 2)) (ea (in 4)))
    (declare (type u32 idx sz ea))
    (if (>= idx *news-count*)
        (ipc-error +r-out-of-range+)
        (progn
          (cond ((= kind 0) (news-store-hdr idx ea sz))
                ((= kind 1) (news-store-msg idx ea sz))
                (t (news-store-img idx ea sz)))
          (news-reply 1 0))))
  nil)

(defun news-cmd-get-item (kind)
  ;; kind 0=header, 1=message, 2=image; (in 1)=index, (in 2)=size, (in 3)=desc, (in 4)=ea -> (ok, copied)
  (declare (type u32 kind))
  (let ((idx (in 1)) (sz (in 2)) (ea (in 4)))
    (declare (type u32 idx sz ea))
    (if (>= idx *news-count*)
        (ipc-error +r-out-of-range+)
        (let ((n (cond ((= kind 0) (news-load-hdr idx ea sz))
                       ((= kind 1) (news-load-msg idx ea sz))
                       (t (news-load-img idx ea sz)))))
          (declare (type u32 n))
          (news-reply 2 0)
          (out 2 n))))
  nil)

(defun news-run ()
  (case *ipc-cmd*
    (#x01 (news-cmd-add))                                     ; AddNotification
    (#x05 (news-reply 2 0) (out 2 *news-count*))              ; GetTotalNotifications
    (#x06 (news-cmd-set-db-hdr))                              ; SetNewsDBHeader
    (#x07 (news-cmd-set-item 0))                              ; SetNotificationHeader
    (#x08 (news-cmd-set-item 1))                              ; SetNotificationMessage
    (#x09 (news-cmd-set-item 2))                              ; SetNotificationImage
    (#x0A (news-cmd-get-db-hdr))                              ; GetNewsDBHeader
    (#x0B (news-cmd-get-item 0))                              ; GetNotificationHeader
    (#x0C (news-cmd-get-item 1))                              ; GetNotificationMessage
    (#x0D (news-cmd-get-item 2))                              ; GetNotificationImage
    (#x0E (news-clear-all) (news-reply 1 0))                  ; ResetNotifications
    (#x13 (news-reply 2 0) (out 2 *news-auto-sync*))          ; GetAutomaticSyncFlag
    (#x14 (setq *news-auto-sync* (logand (in 1) 1))           ; SetAutomaticSyncFlag
          (news-reply 1 0))
    (t (ipc-unknown (iface-of "xspe::ctr::news") *ipc-cmd*)))
  nil)

(defun ipc-news () (news-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x05 #x06 #x07 #x08 #x09 #x0A #x0B #x0C #x0D #x0E #x13 #x14))
    (ctr-body-add "xspe::ctr::news" c 'ipc-news)))
