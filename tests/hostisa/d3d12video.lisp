;;;; d3d12video.lisp - the Direct3D 12 Video media back end's command table
;;;; (src/hostisa/media/d3d12video.lisp) read back and priced.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defun dx12v-size-cost (cmd size which)
  (getf (cdr (assoc size (hostcmd-prop 'd3d12video cmd :cost-by-size))) which))

(dolist (c '((qvga 1100 115200) (hd720 13000 1382400)))
  (destructuring-bind (size bytes nv12) c
    (let* ((stage (hostcmd-cpu 'd3d12video 'stage (list 'bytes bytes)))
           (pack (dx12v-size-cost 'pack size :cpu))
           (submit (dx12v-size-cost 'submit size :cpu))
           (engine (dx12v-size-cost 'engine size :gpu))
           (readback (hostcmd-cpu 'd3d12video 'readback (list 'bytes nv12)))
           (cpu (+ stage pack submit)))
      (format t "~(~a~): GPU-resident CPU stage ~d + pack ~d + submit ~d = ~d ns; engine ~d ns; optional readback ~d ns~%"
              size stage pack submit cpu engine readback))))
(format t "submit ~(~a~) gives ~(~a~); wait ~(~a~) takes ~(~a~)~%"
        (hostcmd-prop 'd3d12video 'submit :kind) (hostcmd-prop 'd3d12video 'submit :gives)
        (hostcmd-prop 'd3d12video 'wait :kind) (hostcmd-prop 'd3d12video 'wait :takes))
(format t "decode splits: ~(~a~)~%" (mapcar #'car (hostcmd-prop 'd3d12video 'decode :splits)))
(format t "flush splits: ~(~a~)~%" (mapcar #'car (hostcmd-prop 'd3d12video 'flush :splits)))
