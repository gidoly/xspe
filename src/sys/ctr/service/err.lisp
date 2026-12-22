;;;; err.lisp - err:f, 3DS Fatal Error display & logging service.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After 3dbrew ("ERR Services"), libctru's errf.h, and Azahar's
;;;; core/hle/service/err/err_f.cpp [AZAHAR] (unverified on a console):
;;;;
;;;;   * Accessible both via svcConnectToPort("err:f") and srv:GetServiceHandle("err:f").
;;;;   * Implements ThrowFatalError (#x01) — records error type, result code, PC, PID,
;;;;     and title ID — and SetUserString (#x02) — records the user message buffer.
;;;;
;;;; Each body reads the request before it writes the reply over it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::err" :services ("err:f") :commands ())

(declaim (type u32 *err-count* *err-last-type* *err-last-result* *err-last-pc*
               *err-last-pid* *err-last-tid-lo* *err-last-tid-hi*
               *err-user-str-len* *err-user-str-w0* *err-user-str-w1*))

(defparameter *err-count* 0)
(defparameter *err-last-type* 0)
(defparameter *err-last-result* 0)
(defparameter *err-last-pc* 0)
(defparameter *err-last-pid* 0)
(defparameter *err-last-tid-lo* 0)
(defparameter *err-last-tid-hi* 0)
(defparameter *err-user-str-len* 0)
(defparameter *err-user-str-w0* 0)
(defparameter *err-user-str-w1* 0)

(defun err-reset ()
  (setq *err-count* 0
        *err-last-type* 0
        *err-last-result* 0
        *err-last-pc* 0
        *err-last-pid* 0
        *err-last-tid-lo* 0
        *err-last-tid-hi* 0
        *err-user-str-len* 0
        *err-user-str-w0* 0
        *err-user-str-w1* 0)
  nil)

(defun err-reply (normal translate)
  (declare (type u32 normal translate))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 +ok+)
  (dotimes (k (- normal 1)) (out (+ k 2) 0))
  nil)

(defun err-cmd-throw ()
  ;; ThrowFatalError (#x01): 32-word ERRF_FatalErrInfo payload
  ;; (in 1)=type|revHigh<<8|revLow<<16, (in 2)=resCode, (in 3)=pcAddr,
  ;; (in 4)=procId, (in 5)=titleId_lo, (in 6)=titleId_hi
  (let ((etype (logand (in 1) #xFF))
        (res (in 2))
        (pc (in 3))
        (pid (in 4))
        (tlo (in 5))
        (thi (in 6)))
    (declare (type u32 etype res pc pid tlo thi))
    (setq *err-count* (+ *err-count* 1)
          *err-last-type* etype
          *err-last-result* res
          *err-last-pc* pc
          *err-last-pid* pid
          *err-last-tid-lo* tlo
          *err-last-tid-hi* thi)
    (say 1 "ctr: err:f: ThrowFatalError type=" (udec etype)
         " res=" (hex res 8) " pc=" (hex pc 8) " pid=" (udec pid))
    (err-reply 1 0))
  nil)

(defun err-cmd-set-user-string ()
  ;; SetUserString (#x02): (in 1)=length, (in 2)=static_desc, (in 3)=buf_ea
  (let ((len (min (in 1) 256))
        (ea (in 3))
        (w0 0)
        (w1 0))
    (declare (type u32 len ea w0 w1))
    (setq *err-user-str-len* len)
    (unless (or (= ea 0) (= len 0))
      (dotimes (i (min len 4))
        (setq w0 (logior w0 (ash (rd8 (+ ea i)) (* i 8)))))
      (when (> len 4)
        (dotimes (i (min (- len 4) 4))
          (setq w1 (logior w1 (ash (rd8 (+ ea 4 i)) (* i 8)))))))
    (setq *err-user-str-w0* w0 *err-user-str-w1* w1)
    (err-reply 1 0))
  nil)

(defun err-run ()
  (case *ipc-cmd*
    (#x01 (err-cmd-throw))
    (#x02 (err-cmd-set-user-string))
    (t (ipc-unknown (iface-of "xspe::ctr::err") *ipc-cmd*)))
  nil)

(defun ipc-err () (err-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x02))
    (ctr-body-add "xspe::ctr::err" c 'ipc-err)))
