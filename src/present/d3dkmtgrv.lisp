;;;; d3dkmtgrv.lisp - compile and dispatch shared grv compute shaders via SM89 on d3dkmt_nv.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defmacro d3dkmt-grv-write-chunk (dst off chunk)
  `(host-d3dkmt-write-mem (+ ,dst ,off) 0 ,chunk))

(define-nv-grv-presenter
  :prefix d3dkmt
  :label "d3dkmt_nv"
  :dst-type u64
  :kern-slot (present-nv-kern-cpu)
  :arg-clear host-d3dkmt-arg-clear
  :arg-set32 host-d3dkmt-arg-set32
  :write-chunk d3dkmt-grv-write-chunk)
