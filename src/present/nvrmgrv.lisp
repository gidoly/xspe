;;;; nvrmgrv.lisp - compile and dispatch shared grv compute shaders via GRVSM89 on Linux NVRM.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defmacro nvrm-grv-write-chunk (dst off chunk)
  `(host-nvrm-map-write-arg (present-nv-buf-map) (+ (wrap 64 ,dst) (wrap 64 ,off)) 0 ,chunk))

(define-nv-grv-presenter
  :prefix nvrm
  :label "nvrm"
  :dst-type u32
  :kern-slot (present-nv-kern-off)
  :arg-clear host-nvrm-arg-clear
  :arg-set32 host-nvrm-arg-set32
  :write-chunk nvrm-grv-write-chunk)
