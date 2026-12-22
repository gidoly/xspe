;;;; am.lisp - am:app, an application asking about its add-on content: its DLC's (--dlc), else none installed.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Azahar's core/hle/service/am/am.cpp for a title with no TMD [AZAHAR], as
;;;; ScarletNX's src/3ds/services/am.c ports it [SCARLETNX] (unverified on a
;;;; console). A title ID's high word says what it is: 0004008Ch an add-on
;;;; content (DLC), 0004000Dh a data title.
;;;;
;;;;   GetDLCContentInfoCount (1001h): a DLC title has one content info (the
;;;;     count Azahar gives for a missing TMD: "the number plus one"); another
;;;;     title is refused, InvalidTID (E0E0801Fh), with 0
;;;;   ListDLCContentInfos (1003h): none listed; another title is refused,
;;;;     InvalidTIDInList (E0E0803Ch)
;;;;   GetDLCTitleInfos (1005h): no title is found (D8A083FAh, NotFound) but
;;;;     for an empty list; a list with another title is refused,
;;;;     InvalidTIDInList; the two buffers handed back
;;;;   ListDataTitleTicketInfos (1007h): no ticket; a title that is neither DLC
;;;;     nor data is refused, InvalidTIDInList, the result alone
;;;;
;;;; A DLC the game plays with (--dlc: loader/dlc.lisp) is answered from its
;;;; TMD as Azahar answers for an installed one ([AZAHAR] am.cpp at 6e42de8,
;;;; as [SCARLETNX] am.c ports it): GetDLCContentInfoCount gives its contents,
;;;; ListDLCContentInfos lists them from the start asked (24 bytes each: the
;;;; place in the TMD, the type, the ID, the size and the state, owned (2) and
;;;; downloaded (1) when the CIA holds it), and GetDLCTitleInfos gives its
;;;; title info when each title asked is one it has (24 bytes: the title ID,
;;;; the main content's size, the title version and type).
;;;;
;;;; Each body reads the request before it writes the reply over it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::am" :services ("am:app") :commands ())

(defconstant +am-dlc+ #x0004008C)
(defconstant +am-data+ #x0004000D)
(defconstant +am-invalid-tid+ #xE0E0801F)
(defconstant +am-invalid-tid-in-list+ #xE0E0803C)
(defconstant +am-not-found+ #xD8A083FA)

(defun am-reply (normal translate result)
  (declare (type u32 normal translate result))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 result)
  nil)

;; the DLC the game plays with, by its title ID
(defun am-given-p (low high)
  (declare (type u32 low high))
  (and (/= *dlc-title* 0) (= (logior low (ash high 32)) *dlc-title*)))

;; GetDLCContentInfoCount(media, title low, title high)
(defun ipc-am-1001 ()
  (let ((dlc (= (in 3) +am-dlc+)) (given (am-given-p (in 2) (in 3))))
    (am-reply 2 0 (if dlc +ok+ +am-invalid-tid+))
    (out 2 (cond (given *dlc-count*) (dlc 1) (t 0))))
  nil)

;; ListDLCContentInfos(count, media, title low, title high, start; the buffer)
(defun ipc-am-1003 ()
  (let ((dlc (= (in 4) +am-dlc+)) (given (am-given-p (in 3) (in 4))) (want (in 1)) (start (in 5))
        (room (ash (in 6) -4)) (ea (in 7)) (listed 0))
    (declare (type u32 want start room ea listed))
    (when given
      (loop for k from start below *dlc-count*
            while (and (< listed want) (<= (* 24 (+ listed 1)) room))
            do (let ((e (+ ea (* 24 listed))))
                 (declare (type u32 e))
                 (guest-zero e 24)
                 (wr16 e k) (wr16 (+ e 2) (aref *dc-type* k)) (wr32 (+ e 4) (aref *dc-id* k))
                 (wr64 (+ e 8) (aref *dc-size* k)) (wr8 (+ e 16) (if (= (aref *dc-present* k) 1) 3 2))
                 (setq listed (+ listed 1)))))
    (am-reply 2 0 (if dlc +ok+ +am-invalid-tid-in-list+))
    (out 2 listed))
  nil)

;; GetDLCTitleInfos(media, count; the titles' buffer, the infos' buffer)
(defun ipc-am-1005 ()
  (let ((count (in 2)) (titles-desc (in 3)) (titles (in 4)) (infos-desc (in 5)) (infos (in 6)) (other nil)
        (all (and (> (in 2) 0) (<= (in 2) 256))))
    (declare (type u32 count titles-desc titles infos-desc infos))
    (dotimes (k (min count 256))
      (unless (= (rd32 (+ titles (* 8 k) 4)) +am-dlc+) (setq other t))
      (unless (am-given-p (rd32 (+ titles (* 8 k))) (rd32 (+ titles (* 8 k) 4))) (setq all nil)))
    ;; written only when each title is one the game has, in the order asked
    (when (and all (not other))
      (dotimes (k count)
        (let ((e (+ infos (* 24 k))))
          (declare (type u32 e))
          (guest-zero e 24)
          (wr64 e *dlc-title*) (wr64 (+ e 8) (if (> *dlc-count* 0) (aref *dc-size* 0) 0))
          (wr16 (+ e 16) *dlc-version*) (wr32 (+ e 20) *dlc-type*))))
    (am-reply 1 4 (cond (other +am-invalid-tid-in-list+) ((and all (not other)) +ok+) ((> count 0) +am-not-found+)
                        (t +ok+)))
    (out 2 titles-desc) (out 3 titles) (out 4 infos-desc) (out 5 infos))
  nil)

;; ListDataTitleTicketInfos(count, title low, title high, start; the buffer)
(defun ipc-am-1007 ()
  (let ((high (in 3)))
    (declare (type u32 high))
    (if (or (= high +am-dlc+) (= high +am-data+))
        (progn (am-reply 2 0 +ok+) (out 2 0))
        (am-reply 1 0 +am-invalid-tid-in-list+)))
  nil)

;; FindDLCContentInfos(media, title low, title high, count; indices buf, infos buf)
(defun ipc-am-1002 ()
  (let ((dlc (= (in 3) +am-dlc+)) (given (am-given-p (in 2) (in 3)))
        (count (min (in 4) 256)) (idx-ea (in 6)) (info-ea (in 8)))
    (declare (type u32 count idx-ea info-ea))
    (when (and dlc given (/= idx-ea 0) (/= info-ea 0))
      (dotimes (i count)
        (let ((idx (rd16 (+ idx-ea (* i 2)))) (e (+ info-ea (* i 24))))
          (declare (type u32 idx e))
          (guest-zero e 24)
          (when (< idx *dlc-count*)
            (wr16 e idx) (wr16 (+ e 2) (aref *dc-type* idx)) (wr32 (+ e 4) (aref *dc-id* idx))
            (wr64 (+ e 8) (aref *dc-size* idx))
            (wr8 (+ e 16) (if (= (aref *dc-present* idx) 1) 3 2))))))
    (am-reply 1 0 (if dlc +ok+ +am-invalid-tid+)))
  nil)

;; DeleteContents(media, title low, title high, count; indices buf)
(defun ipc-am-1004 ()
  (let ((dlc (= (in 3) +am-dlc+)))
    (am-reply 1 0 (if dlc +ok+ +am-invalid-tid+)))
  nil)

;; GetNumDataTitleTickets(title low, title high) -> count
(defun ipc-am-1006 ()
  (let ((high (in 2)))
    (declare (type u32 high))
    (if (or (= high +am-dlc+) (= high +am-data+))
        (progn (am-reply 2 0 +ok+) (out 2 0))
        (am-reply 1 0 +am-invalid-tid+)))
  nil)

;; IsDataTitleInUse(title low, title high) -> in_use
(defun ipc-am-1009 ()
  (let ((high (in 2)))
    (declare (type u32 high))
    (if (or (= high +am-dlc+) (= high +am-data+))
        (progn (am-reply 2 0 +ok+) (out 2 0))
        (am-reply 1 0 +am-invalid-tid+)))
  nil)

;; IsExternalTitleDatabaseInitialized(media) -> initialized
(defun ipc-am-100a ()
  (am-reply 2 0 +ok+)
  (out 2 1)
  nil)

;; GetNumExistingContentInfos(media, title low, title high) -> count
(defun ipc-am-100b ()
  (let ((dlc (= (in 3) +am-dlc+)) (given (am-given-p (in 2) (in 3))) (n 0))
    (declare (type u32 n))
    (when given
      (dotimes (k *dlc-count*)
        (when (= (aref *dc-present* k) 1) (setq n (+ n 1)))))
    (am-reply 2 0 (if dlc +ok+ +am-invalid-tid+))
    (out 2 (if dlc n 0)))
  nil)

;; ListExistingContentInfos(count, media, title low, title high, start; buffer)
(defun ipc-am-100c ()
  (let ((dlc (= (in 4) +am-dlc+)) (given (am-given-p (in 3) (in 4))) (want (in 1)) (start (in 5))
        (room (ash (in 6) -4)) (ea (in 7)) (listed 0))
    (declare (type u32 want start room ea listed))
    (when given
      (loop for k from start below *dlc-count*
            while (and (< listed want) (<= (* 24 (+ listed 1)) room))
            do (when (= (aref *dc-present* k) 1)
                 (let ((e (+ ea (* 24 listed))))
                   (declare (type u32 e))
                   (guest-zero e 24)
                   (wr16 e k) (wr16 (+ e 2) (aref *dc-type* k)) (wr32 (+ e 4) (aref *dc-id* k))
                   (wr64 (+ e 8) (aref *dc-size* k)) (wr8 (+ e 16) 3)
                   (setq listed (+ listed 1))))))
    (am-reply 2 0 (if dlc +ok+ +am-invalid-tid-in-list+))
    (out 2 listed))
  nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (ctr-body-add "xspe::ctr::am" #x1001 'ipc-am-1001)
  (ctr-body-add "xspe::ctr::am" #x1002 'ipc-am-1002)
  (ctr-body-add "xspe::ctr::am" #x1003 'ipc-am-1003)
  (ctr-body-add "xspe::ctr::am" #x1004 'ipc-am-1004)
  (ctr-body-add "xspe::ctr::am" #x1005 'ipc-am-1005)
  (ctr-body-add "xspe::ctr::am" #x1006 'ipc-am-1006)
  (ctr-body-add "xspe::ctr::am" #x1007 'ipc-am-1007)
  (ctr-body-add "xspe::ctr::am" #x1009 'ipc-am-1009)
  (ctr-body-add "xspe::ctr::am" #x100A 'ipc-am-100a)
  (ctr-body-add "xspe::ctr::am" #x100B 'ipc-am-100b)
  (ctr-body-add "xspe::ctr::am" #x100C 'ipc-am-100c))
