;;;; lm.lisp - Horizon lm IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/misc.c ([SCARLETNX]), which is
;;;; ported from Eden (src/core/hle/service/):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018, 2022, 2024 yuzu Emulator Project (GPL-2.0-or-later)
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for lm promoted from service/stubs.

(in-package :os.horizon.service)

(defconstant lm-header #x18)

(defconstant lm-text-max 1000)

(defconstant lm-chunk-line 3)

(defconstant lm-chunk-text 2)

(defconstant lm-chunk-file 4)

(defun lm-log (msg size)
  "the text of the log packet at MSG of SIZE bytes, with its file and line when it has them, to the log. The fields
   after the header are a type byte, a ULEB128 size and the data; each text field, in order, up to LM-TEXT-MAX bytes"
  (declare (type (unsigned-byte 64) msg size))
  (when (>= size lm-header)
    (let* ((end (+ msg lm-header (min (wr32 (+ msg #x14)) (- size lm-header))))
           (p (+ msg lm-header))
           (top *stage-top*)
           (buf (stage-alloc lm-text-max))
           (tn 0) (file 0) (fn 0) (line 0) (stop 0))
      (declare (type (unsigned-byte 64) end p tn file fn line) (type (unsigned-byte 32) top buf stop))
      (loop while (and (< p end) (= stop 0)) do
        (let ((ty (wr8 p)) (n 0) (shift 0) (more 1))
          (declare (type (unsigned-byte 64) n shift more ty))
          (setq p (+ p 1))
          (loop while (and (< p end) (< shift 35) (= more 1)) do
            (let ((b (wr8 p)))
              (declare (type (unsigned-byte 64) b))
              (setq n (logior n (ash (logand b #x7F) shift)) shift (+ shift 7) p (+ p 1))
              (when (= (logand b #x80) 0) (setq more 0))))
          (if (> n (- end p))
              (setq stop 1)
              (progn
                (cond ((= ty lm-chunk-text)
                       (let ((k (min n (- lm-text-max tn))))
                         (declare (type (unsigned-byte 64) k))
                         (when (/= buf 0)
                           (dotimes (i k) (mem-write 8 (+ buf tn i) (wr8 (+ p i)))))
                         (setq tn (+ tn k))))
                      ((= ty lm-chunk-file) (setq file p fn (min n lm-text-max)))
                      ((and (= ty lm-chunk-line) (>= n 4)) (setq line (wr32 p))))
                (setq p (+ p n))))))
      ;; the newlines and NULs at the text's end go. The text is staged in the flat space, where the log reads it
      (loop while (and (> tn 0) (/= buf 0)
                       (or (= (mem-read 8 (+ buf tn -1)) 10) (= (mem-read 8 (+ buf tn -1)) 0)))
            do (setq tn (- tn 1)))
      (when (and (> tn 0) (/= buf 0))
        (let ((fbuf (if (= fn 0) 0 (stage-alloc (wrap 32 fn)))))
          (declare (type (unsigned-byte 32) fbuf))
          (if (= fbuf 0)
              (say 1 "lm: " (text buf (wrap 32 tn)))
              (progn
                (dotimes (i fn) (mem-write 8 (+ fbuf i) (wr8 (+ file i))))
                (say 1 "lm: " (text buf (wrap 32 tn)) " (" (text fbuf (wrap 32 fn)) ":" (udec line) ")")))))
      (setq *stage-top* top)))
  nil)

(declaim
  (type (unsigned-byte 32) *si-lm-dest* *lm-dev-notify-ev*)
  (type (unsigned-byte 8) *si-lm-logging*)
)

(defparameter *si-lm-dest* 0)
(defparameter *si-lm-logging* 0)
(defparameter *lm-dev-notify-ev* event-max)

(defun lm-reset ()
  "reset lm batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *si-lm-dest* 0 *si-lm-logging* 0 *lm-dev-notify-ev* event-max)
  nil)

(defmacro lm-give-event (slot-var)
  (let ((h (gensym "H")))
    `(progn
       (when (= ,slot-var event-max) (setq ,slot-var (event-new 0)))
       (if (= ,slot-var event-max)
           rc-out-of-handles
           (let ((,h (event-new-handle ,slot-var)))
             (declare (type (unsigned-byte 32) ,h))
             (if (= ,h 0) rc-out-of-handles ,h))))))

(defipc-interface "nn::lm::IDevNotificationReceiver" :prefix "si-lm-devnotify" :fallback "stub_ok")
(defipc-interface "nn::lm::ILogGetter" :services ("lm:get") :prefix "si-lm-loggetter" :fallback "stub_ok")

(defipc-command "nn::lm::ILogger" 1 "SetDestination"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-lm-dest* (wr32 in-raw)) rc-ok)

(defipc-command "nn::lm::ILogger" 2 "TransmitHashedLog"
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::lm::ILogger" 3 "DevNotify"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::lm::ILogGetter" 0 "StartLogging"
  (setq *si-lm-logging* 1) rc-ok)

(defipc-command "nn::lm::ILogGetter" 1 "StopLogging"
  (setq *si-lm-logging* 0) rc-ok)

(defipc-command "nn::lm::ILogGetter" 2 "GetLog"
  rc-ok)

(defipc-command "nn::lm::ILogGetter" 100 "CreateDevNotificationReceiver"
  :out-objects ((out-obj0 "nn::lm::IDevNotificationReceiver"))
  (sysmisc-give out-obj0 "nn::lm::IDevNotificationReceiver"))

(defipc-command "nn::lm::IDevNotificationReceiver" 0 "GetReceiveEvent"
  :out-handles ((out-handle0 copy))
  ;; UNVERIFIED: persistent event handle
  (let ((h (lm-give-event *lm-dev-notify-ev*)))
    (declare (type (unsigned-byte 32) h))
    (if (= h rc-out-of-handles) h (progn (setq out-handle0 h) rc-ok))))

(defipc-command "nn::lm::IDevNotificationReceiver" 1 "Receive"
  rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::lm::ILogService" 0 "OpenLogger"
  :args ((pid pid))
  :out-objects ((logger "nn::lm::ILogger"))
  (misc-give logger "nn::lm::ILogger"))

;; SetDestination (1), which misc.swipc did not declare, answers success as each undeclared command of lm does
(defipc-command "nn::lm::ILogger" 0 "Log"
  :buffers ((message #x21))
  (lm-log message message-size) rc-ok)
