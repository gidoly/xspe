;;;; ns.lisp - ns:s & ns:c, 3DS Nintendo Shell process/title launch & power service.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After 3dbrew ("NS Services"), libctru's ns.h, and Azahar's
;;;; core/hle/service/ns/ns_s.cpp [AZAHAR] (unverified on a console):
;;;;
;;;;   * Tracks launched title/FIRM IDs, assigned process IDs, card update
;;;;     session state, and clean shutdown / reboot-to-title requests.
;;;;   * Implements LaunchFIRM (#x01), LaunchTitle (#x02), TerminateApplication (#x03),
;;;;     TerminateProcess (#x04), LaunchApplicationFIRM (#x05), SetFIRMParams4A0 (#x06),
;;;;     CardUpdateInitialize (#x07), CardUpdateShutdown (#x08), ShutdownAsync (#x0E),
;;;;     RebootSystemClean (#x10), TerminateProcessTID (#x11), and RebootToTitle (#x16).
;;;;
;;;; Each body reads the request before it writes the reply over it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::ns" :services ("ns:s" "ns:c") :commands ())

(declaim (type u32 *ns-launch-tid-lo* *ns-launch-tid-hi* *ns-launch-media* *ns-launch-pid*
               *ns-firm-tid-lo* *ns-firm-tid-hi* *ns-card-upd-init*
               *ns-shutdown-req* *ns-reboot-req*
               *ns-reboot-tid-lo* *ns-reboot-tid-hi* *ns-reboot-media*))

(defparameter *ns-launch-tid-lo* 0)
(defparameter *ns-launch-tid-hi* 0)
(defparameter *ns-launch-media* 0)
(defparameter *ns-launch-pid* #x20)
(defparameter *ns-firm-tid-lo* 0)
(defparameter *ns-firm-tid-hi* 0)
(defparameter *ns-card-upd-init* 0)
(defparameter *ns-shutdown-req* 0)
(defparameter *ns-reboot-req* 0)
(defparameter *ns-reboot-tid-lo* 0)
(defparameter *ns-reboot-tid-hi* 0)
(defparameter *ns-reboot-media* 0)

(defun ns-reset ()
  (setq *ns-launch-tid-lo* 0
        *ns-launch-tid-hi* 0
        *ns-launch-media* 0
        *ns-launch-pid* #x20
        *ns-firm-tid-lo* 0
        *ns-firm-tid-hi* 0
        *ns-card-upd-init* 0
        *ns-shutdown-req* 0
        *ns-reboot-req* 0
        *ns-reboot-tid-lo* 0
        *ns-reboot-tid-hi* 0
        *ns-reboot-media* 0)
  nil)

(defun ns-reply (normal translate)
  (declare (type u32 normal translate))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 +ok+)
  (dotimes (k (- normal 1)) (out (+ k 2) 0))
  nil)

(defun ns-run ()
  (case *ipc-cmd*
    (#x01 (setq *ns-firm-tid-lo* (in 1)                       ; LaunchFIRM
                *ns-firm-tid-hi* (in 2))
          (ns-reply 1 0))
    (#x02 (setq *ns-launch-tid-lo* (in 1)                     ; LaunchTitle
                *ns-launch-tid-hi* (in 2)
                *ns-launch-media* (in 3)
                *ns-launch-pid* (+ *ns-launch-pid* 1))
          (ns-reply 2 0)
          (out 2 *ns-launch-pid*))
    (#x03 (setq *ns-launch-tid-lo* 0 *ns-launch-tid-hi* 0)    ; TerminateApplication
          (ns-reply 1 0))
    (#x04 (ns-reply 1 0))                                     ; TerminateProcess
    (#x05 (setq *ns-firm-tid-lo* (in 1)                       ; LaunchApplicationFIRM
                *ns-firm-tid-hi* (in 2))
          (ns-reply 1 0))
    (#x06 (ns-reply 1 0))                                     ; SetFIRMParams4A0
    (#x07 (setq *ns-card-upd-init* 1) (ns-reply 1 0))         ; CardUpdateInitialize
    (#x08 (setq *ns-card-upd-init* 0) (ns-reply 1 0))         ; CardUpdateShutdown
    (#x0E (setq *ns-shutdown-req* 1) (ns-reply 1 0))          ; ShutdownAsync
    (#x10 (setq *ns-reboot-req* 1) (ns-reply 1 0))            ; RebootSystemClean
    (#x11 (ns-reply 1 0))                                     ; TerminateProcessTID
    (#x16 (setq *ns-reboot-media* (in 1)                      ; RebootToTitle
                *ns-reboot-tid-lo* (in 2)
                *ns-reboot-tid-hi* (in 3)
                *ns-reboot-req* 1)
          (ns-reply 1 0))
    (t (ipc-unknown (iface-of "xspe::ctr::ns") *ipc-cmd*)))
  nil)

(defun ipc-ns () (ns-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x02 #x03 #x04 #x05 #x06 #x07 #x08 #x0E #x10 #x11 #x16))
    (ctr-body-add "xspe::ctr::ns" c 'ipc-ns)))
