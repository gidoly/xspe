;;;; nim.lisp - nim:s / nim:u & nim:aoc, 3DS Network Installation Manager services.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After 3dbrew ("NIM Services"), libctru's nim.h, and Azahar's
;;;; core/hle/service/nim/ [AZAHAR] (unverified on a console):
;;;;
;;;;   * nim:s / nim:u: system update checks (CheckForSysUpdateEvent #x01,
;;;;     CheckSysUpdateAvailable #x02/#x42), download lifecycle (Initialize #x29,
;;;;     ListTitles #x0A, StartDownload #x0B, GetProgress #x0C, CancelDownload #x0D,
;;;;     GetTitleDownloadState #x13).
;;;;   * nim:aoc: add-on content download/registration manager (Initialize #x01,
;;;;     Finalize #x02, RegisterTitle #x03, UnregisterTitle #x04,
;;;;     GetRegisteredTitleCount #x05, ListRegisteredTitles #x06, CheckForUpdate #x09,
;;;;     GetProgress #x18, Cancel #x21).
;;;;
;;;; Each body reads the request before it writes the reply over it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::nim-s" :services ("nim:s" "nim:u") :commands ())
(defctr-interface "xspe::ctr::nim-aoc" :services ("nim:aoc") :commands ())

(defconstant +nim-max-aoc+ 16)
(defconstant +nim-dl-idle+ 0)
(defconstant +nim-dl-active+ 1)
(defconstant +nim-dl-done+ 2)
(defconstant +nim-dl-cancelled+ 3)

(declaim (type u32 *nim-init* *nim-dl-state* *nim-dl-tid-lo* *nim-dl-tid-hi*
               *nim-dl-done* *nim-dl-total* *nim-aoc-init* *nim-aoc-count*
               *nim-aoc-dl-state*)
         (type (simple-array u32 (16)) *nim-aoc-tid-lo* *nim-aoc-tid-hi*))

(defparameter *nim-init* 0)
(defparameter *nim-dl-state* 0)
(defparameter *nim-dl-tid-lo* 0)
(defparameter *nim-dl-tid-hi* 0)
(defparameter *nim-dl-done* 0)
(defparameter *nim-dl-total* 0)
(defparameter *nim-aoc-init* 0)
(defparameter *nim-aoc-count* 0)
(defparameter *nim-aoc-dl-state* 0)
(defparameter *nim-aoc-tid-lo* (make-array 16 :element-type 'u32 :initial-element 0))
(defparameter *nim-aoc-tid-hi* (make-array 16 :element-type 'u32 :initial-element 0))

(defun nim-reset ()
  (setq *nim-init* 0
        *nim-dl-state* 0
        *nim-dl-tid-lo* 0
        *nim-dl-tid-hi* 0
        *nim-dl-done* 0
        *nim-dl-total* 0
        *nim-aoc-init* 0
        *nim-aoc-count* 0
        *nim-aoc-dl-state* 0)
  (dotimes (i +nim-max-aoc+)
    (setf (aref *nim-aoc-tid-lo* i) 0
          (aref *nim-aoc-tid-hi* i) 0))
  nil)

(defun nim-reply (normal translate)
  (declare (type u32 normal translate))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 +ok+)
  (dotimes (k (- normal 1)) (out (+ k 2) 0))
  nil)

;;; ---- nim:s / nim:u -------------------------------------------------------------------------------

(defun nim-s-run ()
  (case *ipc-cmd*
    (#x01 (nim-reply 2 0) (out 2 0))                          ; CheckForSysUpdateEvent
    (#x02 (nim-reply 2 0) (out 2 0))                          ; CheckSysUpdateAvailable
    (#x0A (nim-reply 2 0)                                     ; ListTitles
          (out 2 (if (= *nim-dl-state* +nim-dl-active+) 1 0)))
    (#x0B (setq *nim-dl-tid-lo* (in 1)                        ; StartDownload
                *nim-dl-tid-hi* (in 2)
                *nim-dl-total* (in 3)
                *nim-dl-done* 0
                *nim-dl-state* +nim-dl-active+)
          (nim-reply 1 0))
    (#x0C (nim-reply 4 0)                                     ; GetProgress
          (out 2 *nim-dl-state*)
          (out 3 *nim-dl-done*)
          (out 4 *nim-dl-total*))
    (#x0D (setq *nim-dl-state* +nim-dl-cancelled+)            ; CancelDownload
          (nim-reply 1 0))
    (#x13 (let ((lo (in 1)) (hi (in 2)))                      ; GetTitleDownloadState
            (declare (type u32 lo hi))
            (nim-reply 2 0)
            (out 2 (if (and (= lo *nim-dl-tid-lo*) (= hi *nim-dl-tid-hi*))
                       *nim-dl-state*
                       +nim-dl-idle+))))
    (#x29 (setq *nim-init* 1) (nim-reply 1 0))                ; Initialize
    (#x42 (nim-reply 2 0) (out 2 0))                          ; CheckSysUpdateAvailable2
    (t (ipc-unknown (iface-of "xspe::ctr::nim-s") *ipc-cmd*)))
  nil)

(defun ipc-nim-s () (nim-s-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x02 #x0A #x0B #x0C #x0D #x13 #x29 #x42))
    (ctr-body-add "xspe::ctr::nim-s" c 'ipc-nim-s)))

;;; ---- nim:aoc -------------------------------------------------------------------------------------

(defun nim-aoc-find (lo hi)
  (declare (type u32 lo hi))
  (let ((found +nim-max-aoc+))
    (declare (type u32 found))
    (dotimes (i *nim-aoc-count*)
      (when (and (= found +nim-max-aoc+)
                 (= (aref *nim-aoc-tid-lo* i) lo)
                 (= (aref *nim-aoc-tid-hi* i) hi))
        (setq found i)))
    found))

(defun nim-aoc-register ()
  (let ((lo (in 1)) (hi (in 2)))
    (declare (type u32 lo hi))
    (let ((idx (nim-aoc-find lo hi)))
      (declare (type u32 idx))
      (cond ((< idx +nim-max-aoc+) (nim-reply 1 0))
            ((>= *nim-aoc-count* +nim-max-aoc+) (ipc-error +r-out-of-memory+))
            (t (setf (aref *nim-aoc-tid-lo* *nim-aoc-count*) lo
                     (aref *nim-aoc-tid-hi* *nim-aoc-count*) hi)
               (setq *nim-aoc-count* (+ *nim-aoc-count* 1))
               (nim-reply 1 0)))))
  nil)

(defun nim-aoc-unregister ()
  (let ((lo (in 1)) (hi (in 2)))
    (declare (type u32 lo hi))
    (let ((idx (nim-aoc-find lo hi)))
      (declare (type u32 idx))
      (if (>= idx +nim-max-aoc+)
          (ipc-error +r-not-found+)
          (let ((last (- *nim-aoc-count* 1)))
            (declare (type u32 last))
            (setf (aref *nim-aoc-tid-lo* idx) (aref *nim-aoc-tid-lo* last)
                  (aref *nim-aoc-tid-hi* idx) (aref *nim-aoc-tid-hi* last)
                  (aref *nim-aoc-tid-lo* last) 0
                  (aref *nim-aoc-tid-hi* last) 0)
            (setq *nim-aoc-count* last)
            (nim-reply 1 0)))))
  nil)

(defun nim-aoc-list ()
  ;; ListRegisteredTitles (#x06): (in 1)=max_count, (in 2)=desc, (in 3)=out_ea
  (let ((want (min (in 1) *nim-aoc-count*))
        (ea (in 3)))
    (declare (type u32 want ea))
    (unless (= ea 0)
      (dotimes (i want)
        (wr32 (+ ea (* i 8)) (aref *nim-aoc-tid-lo* i))
        (wr32 (+ ea (* i 8) 4) (aref *nim-aoc-tid-hi* i))))
    (nim-reply 2 0)
    (out 2 want))
  nil)

(defun nim-aoc-run ()
  (case *ipc-cmd*
    (#x01 (setq *nim-aoc-init* 1) (nim-reply 1 0))            ; Initialize
    (#x02 (setq *nim-aoc-init* 0) (nim-reply 1 0))            ; Finalize
    (#x03 (nim-aoc-register))                                 ; RegisterTitle
    (#x04 (nim-aoc-unregister))                               ; UnregisterTitle
    (#x05 (nim-reply 2 0) (out 2 *nim-aoc-count*))            ; GetRegisteredTitleCount
    (#x06 (nim-aoc-list))                                     ; ListRegisteredTitles
    (#x09 (nim-reply 2 0) (out 2 0))                          ; CheckForUpdate
    (#x18 (nim-reply 3 0) (out 2 *nim-aoc-dl-state*) (out 3 0)) ; GetProgress
    (#x21 (setq *nim-aoc-dl-state* 0) (nim-reply 1 0))        ; Cancel
    (t (ipc-unknown (iface-of "xspe::ctr::nim-aoc") *ipc-cmd*)))
  nil)

(defun ipc-nim-aoc () (nim-aoc-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x02 #x03 #x04 #x05 #x06 #x09 #x18 #x21))
    (ctr-body-add "xspe::ctr::nim-aoc" c 'ipc-nim-aoc)))
