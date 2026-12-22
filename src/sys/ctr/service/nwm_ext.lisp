;;;; nwm_ext.lisp - nwm::EXT & nwm::INF, 3DS Wireless Extension & Infrastructure services.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After 3dbrew ("NWM Services"), libctru's nwmext.h, and Azahar's
;;;; core/hle/service/nwm/nwm_ext.cpp & nwm_inf.cpp [AZAHAR] (unverified on a console):
;;;;
;;;;   * Complements nwm::UDS (uds.lisp) with the NWM wireless radio control
;;;;     (nwm::EXT) and infrastructure Wi-Fi (nwm::INF) interfaces.
;;;;   * nwm::EXT implements RecvBeaconBroadcastData (#x01) and
;;;;     ControlWirelessEnabled (#x08).
;;;;   * nwm::INF implements Initialize (#x01), Shutdown (#x02),
;;;;     GetWirelessStatus (#x03), GetMacAddress (#x04), Connect (#x06),
;;;;     and Disconnect (#x07).
;;;;
;;;; Each body reads the request before it writes the reply over it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::nwm-ext" :services ("nwm::EXT") :commands ())
(defctr-interface "xspe::ctr::nwm-inf" :services ("nwm::INF") :commands ())

(declaim (type u32 *nwm-wireless-enabled* *nwm-inf-init* *nwm-inf-connected*
               *nwm-inf-profile* *nwm-beacon-polls*))

(defparameter *nwm-wireless-enabled* 1)
(defparameter *nwm-inf-init* 0)
(defparameter *nwm-inf-connected* 0)
(defparameter *nwm-inf-profile* 0)
(defparameter *nwm-beacon-polls* 0)

(defun nwm-ext-reset ()
  (setq *nwm-wireless-enabled* 1
        *nwm-inf-init* 0
        *nwm-inf-connected* 0
        *nwm-inf-profile* 0
        *nwm-beacon-polls* 0)
  nil)

(defun nwm-ext-reply (normal translate)
  (declare (type u32 normal translate))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 +ok+)
  (dotimes (k (- normal 1)) (out (+ k 2) 0))
  nil)

(defun nwm-ext-run ()
  (case *ipc-cmd*
    (#x01 (let ((sz (min (in 1) #x400))                       ; RecvBeaconBroadcastData
                (ea (in 3)))
            (declare (type u32 sz ea))
            (setq *nwm-beacon-polls* (+ *nwm-beacon-polls* 1))
            (unless (or (= ea 0) (= sz 0)) (host-mem-zero ea sz))
            (nwm-ext-reply 2 0)
            (out 2 0)))
    (#x08 (setq *nwm-wireless-enabled* (logand (in 1) 1))     ; ControlWirelessEnabled
          (nwm-ext-reply 1 0))
    (t (ipc-unknown (iface-of "xspe::ctr::nwm-ext") *ipc-cmd*)))
  nil)

(defun nwm-inf-run ()
  (case *ipc-cmd*
    (#x01 (setq *nwm-inf-init* 1) (nwm-ext-reply 1 0))        ; Initialize
    (#x02 (setq *nwm-inf-init* 0 *nwm-inf-connected* 0)       ; Shutdown
          (nwm-ext-reply 1 0))
    (#x03 (nwm-ext-reply 2 0)                                 ; GetWirelessStatus
          (out 2 *nwm-wireless-enabled*))
    (#x04 (let ((ea (in 2)))                                  ; GetMacAddress
            (declare (type u32 ea))
            ;; Synthetic Nintendo OUI MAC: 00:1F:32:58:53:50 ("XSP")
            (unless (= ea 0)
              (wr8 ea #x00) (wr8 (+ ea 1) #x1F) (wr8 (+ ea 2) #x32)
              (wr8 (+ ea 3) #x58) (wr8 (+ ea 4) #x53) (wr8 (+ ea 5) #x50))
            (nwm-ext-reply 3 0)
            (out 2 #x58321F00)
            (out 3 #x00005053)))
    (#x06 (setq *nwm-inf-profile* (in 1)                      ; Connect
                *nwm-inf-connected* 0)
          (nwm-ext-reply 1 0))
    (#x07 (setq *nwm-inf-connected* 0) (nwm-ext-reply 1 0))   ; Disconnect
    (t (ipc-unknown (iface-of "xspe::ctr::nwm-inf") *ipc-cmd*)))
  nil)

(defun ipc-nwm-ext () (nwm-ext-run))
(defun ipc-nwm-inf () (nwm-inf-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x08))
    (ctr-body-add "xspe::ctr::nwm-ext" c 'ipc-nwm-ext))
  (dolist (c '(#x01 #x02 #x03 #x04 #x06 #x07))
    (ctr-body-add "xspe::ctr::nwm-inf" c 'ipc-nwm-inf)))
