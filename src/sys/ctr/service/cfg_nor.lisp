;;;; cfg_nor.lisp - cfg:nor, 3DS SPI NOR Flash configuration service.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; After 3dbrew ("CFG_NOR Services"), libctru's cfgnor.h, and Azahar's
;;;; core/hle/service/cfg/cfg_nor.cpp [AZAHAR] (unverified on a console):
;;;;
;;;;   * Backed by a 4096-byte in-memory SPI NOR flash window so ReadData
;;;;     and WriteData round-trip persistently within a session.
;;;;   * Implements Initialize (#x01), Shutdown (#x02), ReadData (#x05),
;;;;     WriteData (#x06), ReadIdentification (#x09), and ReadStatusRegister (#x0A).
;;;;
;;;; Each body reads the request before it writes the reply over it.

(in-package :sys.ctr.hle)

(defctr-interface "xspe::ctr::cfg-nor" :services ("cfg:nor") :commands ())

(declaim (type (simple-array u8 (4096)) *cfgnor-mem*)
         (type u32 *cfgnor-init* *cfgnor-status*))

(defparameter *cfgnor-mem* (make-array 4096 :element-type 'u8 :initial-element #xFF))
(defparameter *cfgnor-init* 0)
(defparameter *cfgnor-status* 0)

(defun cfg-nor-reset ()
  (dotimes (i 4096) (setf (aref *cfgnor-mem* i) #xFF))
  (setq *cfgnor-init* 0
        *cfgnor-status* 0)
  nil)

(defun cfg-nor-reply (normal translate)
  (declare (type u32 normal translate))
  (out 0 (logior (ash *ipc-cmd* 16) (ash normal 6) translate))
  (out 1 +ok+)
  (dotimes (k (- normal 1)) (out (+ k 2) 0))
  nil)

(defun cfg-nor-cmd-read ()
  ;; ReadData (#x05): (in 1)=offset, (in 2)=size, (in 3)=desc, (in 4)=out_ea
  (let ((off (logand (in 1) 4095))
        (sz (min (in 2) 4096))
        (ea (in 4)))
    (declare (type u32 off sz ea))
    (unless (or (= ea 0) (= sz 0))
      (dotimes (i sz)
        (wr8 (+ ea i) (aref *cfgnor-mem* (logand (+ off i) 4095)))))
    (cfg-nor-reply 1 0))
  nil)

(defun cfg-nor-cmd-write ()
  ;; WriteData (#x06): (in 1)=offset, (in 2)=size, (in 3)=desc, (in 4)=in_ea
  (let ((off (logand (in 1) 4095))
        (sz (min (in 2) 4096))
        (ea (in 4)))
    (declare (type u32 off sz ea))
    (unless (or (= ea 0) (= sz 0))
      (dotimes (i sz)
        (setf (aref *cfgnor-mem* (logand (+ off i) 4095)) (rd8 (+ ea i)))))
    (cfg-nor-reply 1 0))
  nil)

(defun cfg-nor-run ()
  (case *ipc-cmd*
    (#x01 (setq *cfgnor-init* 1) (cfg-nor-reply 1 0))         ; Initialize
    (#x02 (setq *cfgnor-init* 0) (cfg-nor-reply 1 0))         ; Shutdown
    (#x05 (cfg-nor-cmd-read))                                 ; ReadData
    (#x06 (cfg-nor-cmd-write))                                ; WriteData
    (#x09 (cfg-nor-reply 2 0) (out 2 #x00122020))             ; ReadIdentification (JEDEC ID)
    (#x0A (cfg-nor-reply 2 0) (out 2 *cfgnor-status*))        ; ReadStatusRegister
    (t (ipc-unknown (iface-of "xspe::ctr::cfg-nor") *ipc-cmd*)))
  nil)

(defun ipc-cfg-nor () (cfg-nor-run))
(eval-when (:compile-toplevel :load-toplevel :execute)
  (dolist (c '(#x01 #x02 #x05 #x06 #x09 #x0A))
    (ctr-body-add "xspe::ctr::cfg-nor" c 'ipc-cfg-nor)))
