;;;; mvd.lisp - mvd:STD, New 3DS Hardware H.264 Video Decoder service.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After 3dbrew ("MVD Services"), libctru's mvd.h, and Azahar's
;;;; core/hle/service/mvd/mvd_std.cpp [AZAHAR] (unverified on a console):
;;;;
;;;;   * Models the New 3DS MVD hardware decoder lifecycle (Initialize/Shutdown),
;;;;     work buffer & image size calculation, NAL unit submission counter,
;;;;     frame rendering control, decoder status, and 64-byte config store.
;;;;   * Implements Initialize (#x01), Shutdown (#x02), CalculateWorkBufSize (#x03),
;;;;     CalculateImageSize (#x04), ProcessNALUnit (#x08), ControlFrameRendering
;;;;     (#x09), GetStatus (#x0A), SetConfig (#x1D), and GetConfig (#x1E).
;;;;
;;;; Each body reads the request before it writes the reply over it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::mvd" :services ("mvd:STD") :commands ())

(defconstant +mvd-status-uninit+ 0)
(defconstant +mvd-status-idle+ 1)
(defconstant +mvd-status-decoded+ 2)
(defconstant +mvd-cfg-cap+ 268)

(declaim (type u32 *mvd-initialized* *mvd-mode* *mvd-input-type* *mvd-output-type*
               *mvd-workbuf-size* *mvd-status* *mvd-frames-decoded* *mvd-cfg-len*)
         (type (simple-array u8 (268)) *mvd-cfg*))

(defparameter *mvd-initialized* 0)
(defparameter *mvd-mode* 0)
(defparameter *mvd-input-type* 0)
(defparameter *mvd-output-type* 0)
(defparameter *mvd-workbuf-size* 0)
(defparameter *mvd-status* +mvd-status-uninit+)
(defparameter *mvd-frames-decoded* 0)
(defparameter *mvd-cfg-len* 0)
(defparameter *mvd-cfg* (make-array 268 :element-type 'u8 :initial-element 0))

(defun mvd-reset ()
  (setq *mvd-initialized* 0 *mvd-mode* 0 *mvd-input-type* 0 *mvd-output-type* 0
        *mvd-workbuf-size* 0 *mvd-status* +mvd-status-uninit+
        *mvd-frames-decoded* 0 *mvd-cfg-len* 0)
  (dotimes (i +mvd-cfg-cap+) (setf (aref *mvd-cfg* i) 0))
  nil)

(defun mvd-reply (normal translate)
  (declare (type u32 normal translate))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 +ok+)
  (dotimes (k (- normal 1)) (out (+ k 2) 0))
  nil)

(defun mvd-cmd-calc-workbuf ()
  ;; CalculateWorkBufSize: (in 1)=width, (in 2)=height -> (out 2)=bytes
  (let* ((w (in 1)) (h (in 2))
         (sz (max #x100000 (* (* w h) 6))))
    (declare (type u32 w h sz))
    (mvd-reply 2 0)
    (out 2 sz))
  nil)

(defun mvd-cmd-calc-image ()
  ;; CalculateImageSize: (in 1)=width, (in 2)=height, (in 3)=format -> (out 2)=bytes
  (let* ((w (in 1)) (h (in 2)) (fmt (in 3))
         (bpp (case fmt (0 2) (1 3) (2 4) (t 2))))
    (declare (type u32 w h fmt bpp))
    (mvd-reply 2 0)
    (out 2 (* (* w h) bpp)))
  nil)

(defun mvd-cmd-set-config ()
  ;; SetConfig: (in 1)=size, (in 2)=desc, (in 3)=ea
  (let ((n (min (in 1) +mvd-cfg-cap+)) (ea (in 3)))
    (declare (type u32 n ea))
    (unless (= ea 0)
      (dotimes (i n) (setf (aref *mvd-cfg* i) (rd8 (+ ea i)))))
    (setq *mvd-cfg-len* n)
    (mvd-reply 1 0))
  nil)

(defun mvd-cmd-get-config ()
  ;; GetConfig: (in 1)=size, (in 2)=desc, (in 3)=ea
  (let ((n (min (in 1) *mvd-cfg-len*)) (ea (in 3)))
    (declare (type u32 n ea))
    (unless (= ea 0)
      (dotimes (i n) (wr8 (+ ea i) (aref *mvd-cfg* i))))
    (mvd-reply 1 0))
  nil)

(defun mvd-run ()
  (case *ipc-cmd*
    (#x01 (setq *mvd-mode* (in 1) *mvd-input-type* (in 2)     ; Initialize
                *mvd-output-type* (in 3) *mvd-workbuf-size* (in 4)
                *mvd-initialized* 1 *mvd-status* +mvd-status-idle+)
          (mvd-reply 1 0))
    (#x02 (setq *mvd-initialized* 0 *mvd-status* +mvd-status-uninit+) ; Shutdown
          (mvd-reply 1 0))
    (#x03 (mvd-cmd-calc-workbuf))                             ; CalculateWorkBufSize
    (#x04 (mvd-cmd-calc-image))                               ; CalculateImageSize
    (#x08 (if (= *mvd-initialized* 0)                         ; ProcessNALUnit
              (ipc-error +r-invalid-state+)
              (progn
                (setq *mvd-frames-decoded* (+ *mvd-frames-decoded* 1)
                      *mvd-status* +mvd-status-decoded+)
                (mvd-reply 2 0)
                (out 2 0))))
    (#x09 (if (= *mvd-initialized* 0)                         ; ControlFrameRendering
              (ipc-error +r-invalid-state+)
              (mvd-reply 1 0)))
    (#x0A (mvd-reply 2 0) (out 2 *mvd-status*))               ; GetStatus
    (#x1D (mvd-cmd-set-config))                               ; SetConfig
    (#x1E (mvd-cmd-get-config))                               ; GetConfig
    (t (ipc-unknown (iface-of "xspe::ctr::mvd") *ipc-cmd*)))
  nil)

(defun ipc-mvd () (mvd-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x02 #x03 #x04 #x08 #x09 #x0A #x1D #x1E))
    (ctr-body-add "xspe::ctr::mvd" c 'ipc-mvd)))
