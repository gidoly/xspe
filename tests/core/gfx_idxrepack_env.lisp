;;;; gfx_idxrepack_env.lisp - minimal host-neutral :present package & struct stub for core_gfx_idxrepack.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :present
  (:use :cl :core))

(in-package :present)

(defstruct (present (:conc-name pr-))
  (uploads 0 :type u32)
  (upload 0 :type u32)
  (open 1 :type u8))

(defmacro present-max-images () 64)
(defun present-guest-bytes-hash (addr bytes) (declare (ignore addr bytes)) 0)
