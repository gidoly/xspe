;;;; presentdx12.lisp - the PS3's RSX events routed to the Direct3D 12 presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.ps3.present
  (:use :cl :core :lib :isa.rsx :present :rsxdx12)
  (:export #:ps3-present-status #:ps3-present-forget-uploads #:ps3-trace-until))

(in-package :rsxdx12)

(defun rsx-event (rsx kind)
  "the RSX's events while the DX12 presenter is open"
  (declare (type rsx rsx) (type u8 kind))
  (let ((p *present*))
    (when (= (pr-open p) 1)
      (cond ((= kind +rsx-event-clear+) (rsxdx12-clear p rsx))
            ((= kind +rsx-event-draw+) (rsxdx12-draw p rsx))
            ((= kind +rsx-event-flip+) (rsxdx12-flip p rsx))
            ((= kind +rsx-event-sync+) (rsxdx12-sync p rsx)))))
  nil)

(in-package :sys.ps3.present)

(defun ps3-present-status ()
  (rsxdx12-status)
  nil)

(defun ps3-present-forget-uploads ()
  (rsxdx12-forget-uploads)
  nil)

(defun ps3-trace-until (frames)
  (declare (type u32 frames) (ignore frames))
  nil)
