;;;; pm.lisp - pm:app & pm:dbg, 3DS Process Manager services.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After 3dbrew ("PM Services"), libctru's pmapp.h & pmdbg.h, and Azahar's
;;;; core/hle/service/pm/pm_app.cpp & pm_dbg.cpp [AZAHAR] (unverified on a console):
;;;;
;;;;   * pm:app manages application/title process launch, FIRM launch parameters,
;;;;     ExHeader flags, CPU/app resource limits, and termination.
;;;;   * pm:dbg provides debug process launch and queued process execution.
;;;;   * Implements pm:app #x01..#x0D and pm:dbg #x01..#x03.
;;;;
;;;; Each body reads the request before it writes the reply over it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::pm-app" :services ("pm:app") :commands ())
(defctr-interface "xspe::ctr::pm-dbg" :services ("pm:dbg") :commands ())

(declaim (type (simple-array u8 (64)) *pm-firm-params*)
         (type u32 *pm-next-pid* *pm-cur-tid-lo* *pm-cur-tid-hi* *pm-cur-media*
               *pm-firm-tid-lo* *pm-firm-params-len* *pm-res-limit*
               *pm-reboot-prepared* *pm-term-count* *pm-dbg-queued-pid*))

(defparameter *pm-firm-params* (make-array 64 :element-type 'u8 :initial-element 0))
(defparameter *pm-next-pid* #x30)
(defparameter *pm-cur-tid-lo* 0)
(defparameter *pm-cur-tid-hi* 0)
(defparameter *pm-cur-media* 0)
(defparameter *pm-firm-tid-lo* 0)
(defparameter *pm-firm-params-len* 0)
(defparameter *pm-res-limit* 32)
(defparameter *pm-reboot-prepared* 0)
(defparameter *pm-term-count* 0)
(defparameter *pm-dbg-queued-pid* 0)

(defun pm-reset ()
  (dotimes (i 64) (setf (aref *pm-firm-params* i) 0))
  (setq *pm-next-pid* #x30
        *pm-cur-tid-lo* 0
        *pm-cur-tid-hi* 0
        *pm-cur-media* 0
        *pm-firm-tid-lo* 0
        *pm-firm-params-len* 0
        *pm-res-limit* 32
        *pm-reboot-prepared* 0
        *pm-term-count* 0
        *pm-dbg-queued-pid* 0)
  nil)

(defun pm-reply (normal translate)
  (declare (type u32 normal translate))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 +ok+)
  (dotimes (k (- normal 1)) (out (+ k 2) 0))
  nil)

(defun pm-cmd-get-firm-params ()
  ;; GetFIRMLaunchParams (#x07): (in 1)=size, (in 2)=desc, (in 3)=out_ea
  (let ((n (min (in 1) *pm-firm-params-len*))
        (ea (in 3)))
    (declare (type u32 n ea))
    (unless (or (= ea 0) (= n 0))
      (dotimes (i n)
        (wr8 (+ ea i) (aref *pm-firm-params* i))))
    (pm-reply 1 0))
  nil)

(defun pm-cmd-set-firm-params ()
  ;; SetFIRMLaunchParams (#x09): (in 1)=size, (in 2)=desc, (in 3)=in_ea
  (let ((n (min (in 1) 64))
        (ea (in 3)))
    (declare (type u32 n ea))
    (setq *pm-firm-params-len* n)
    (unless (or (= ea 0) (= n 0))
      (dotimes (i n)
        (setf (aref *pm-firm-params* i) (rd8 (+ ea i)))))
    (pm-reply 1 0))
  nil)

(defun pm-app-run ()
  (case *ipc-cmd*
    (#x01 (setq *pm-cur-tid-lo* (in 1)                        ; LaunchTitle
                *pm-cur-tid-hi* (in 2)
                *pm-cur-media* (in 3)
                *pm-next-pid* (+ *pm-next-pid* 1))
          (pm-reply 3 0)
          (out 2 *pm-next-pid*)
          (out 3 0))
    (#x02 (setq *pm-firm-tid-lo* (in 1)                       ; LaunchFIRMSetParams
                *pm-firm-params-len* (min (in 2) 64))
          (pm-reply 1 0))
    (#x03 (setq *pm-cur-tid-lo* 0 *pm-cur-tid-hi* 0           ; TerminateApplication
                *pm-term-count* (+ *pm-term-count* 1))
          (pm-reply 1 0))
    (#x04 (setq *pm-term-count* (+ *pm-term-count* 1))        ; TerminateTitle
          (pm-reply 1 0))
    (#x05 (setq *pm-term-count* (+ *pm-term-count* 1))        ; TerminateProcess
          (pm-reply 1 0))
    (#x06 (setq *pm-reboot-prepared* 1) (pm-reply 1 0))       ; PrepareForReboot
    (#x07 (pm-cmd-get-firm-params))                           ; GetFIRMLaunchParams
    (#x08 (pm-reply 3 0) (out 2 #x00000001) (out 3 0))        ; GetTitleExHeaderFlags
    (#x09 (pm-cmd-set-firm-params))                           ; SetFIRMLaunchParams
    (#x0A (setq *pm-res-limit* (in 2)) (pm-reply 1 0))        ; SetAppResourceLimit
    (#x0B (pm-reply 2 0) (out 2 *pm-res-limit*))              ; GetAppResourceLimit
    (#x0C (setq *pm-cur-tid-lo* 0 *pm-cur-tid-hi* 0)          ; UnregisterProcess
          (pm-reply 1 0))
    (#x0D (setq *pm-cur-tid-lo* (in 1)                        ; LaunchTitleUpdate
                *pm-cur-tid-hi* (in 2))
          (pm-reply 1 0))
    (t (ipc-unknown (iface-of "xspe::ctr::pm-app") *ipc-cmd*)))
  nil)

(defun pm-dbg-run ()
  (case *ipc-cmd*
    (#x01 (setq *pm-cur-tid-lo* (in 1)                        ; LaunchAppDebug
                *pm-cur-tid-hi* (in 2)
                *pm-next-pid* (+ *pm-next-pid* 1)
                *pm-dbg-queued-pid* *pm-next-pid*)
          (pm-reply 2 0)
          (out 2 *pm-next-pid*))
    (#x02 (setq *pm-cur-tid-lo* (in 1)                        ; LaunchApp
                *pm-cur-tid-hi* (in 2)
                *pm-next-pid* (+ *pm-next-pid* 1))
          (pm-reply 2 0)
          (out 2 *pm-next-pid*))
    (#x03 (let ((pid *pm-dbg-queued-pid*))                    ; RunQueuedProcess
            (declare (type u32 pid))
            (setq *pm-dbg-queued-pid* 0)
            (pm-reply 2 0)
            (out 2 pid)))
    (t (ipc-unknown (iface-of "xspe::ctr::pm-dbg") *ipc-cmd*)))
  nil)

(defun ipc-pm-app () (pm-app-run))
(defun ipc-pm-dbg () (pm-dbg-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x02 #x03 #x04 #x05 #x06 #x07 #x08 #x09 #x0A #x0B #x0C #x0D))
    (ctr-body-add "xspe::ctr::pm-app" c 'ipc-pm-app))
  (dolist (c '(#x01 #x02 #x03))
    (ctr-body-add "xspe::ctr::pm-dbg" c 'ipc-pm-dbg)))
