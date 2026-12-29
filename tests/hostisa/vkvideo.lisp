;;;; vkvideo.lisp - the Vulkan Video media back end's command table (src/hostisa/media/vkvideo.lisp) read back
;;;; and priced: CPU staging/parsing/submit apart from GPU decode silicon, plus decode/flush splits.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defun vkvideo-size-cost (cmd size which)
  (getf (cdr (assoc size (hostcmd-prop 'vkvideo cmd :cost-by-size))) which))

(dolist (c '((qvga 1100 115200) (hd720 13000 1382400)))
  (destructuring-bind (size bytes nv12) c
    (let* ((stage (hostcmd-cpu 'vkvideo 'stage (list 'bytes bytes)))
           (parse (vkvideo-size-cost 'parse size :cpu))
           (submit (vkvideo-size-cost 'submit size :cpu))
           (engine (vkvideo-size-cost 'engine size :gpu))
           (readback (hostcmd-cpu 'vkvideo 'readback (list 'bytes nv12)))
           (cpu (+ stage parse submit readback)))
      (format t "~(~a~): CPU stage ~d + parse ~d + submit ~d + readback ~d = ~d ns; engine ~d ns; blocked ~d ns~%"
              size stage parse submit readback cpu engine (max 0 (- engine (- cpu readback)))))))
(format t "submit ~(~a~) gives ~(~a~); wait ~(~a~) takes ~(~a~)~%"
        (hostcmd-prop 'vkvideo 'submit :kind) (hostcmd-prop 'vkvideo 'submit :gives)
        (hostcmd-prop 'vkvideo 'wait :kind) (hostcmd-prop 'vkvideo 'wait :takes))
(format t "decode splits: ~(~a~)~%" (mapcar #'car (hostcmd-prop 'vkvideo 'decode :splits)))
(format t "flush splits: ~(~a~), ~d ns a 720p picture's CPU~%" (mapcar #'car (hostcmd-prop 'vkvideo 'flush :splits))
        (hostcmd-cpu 'vkvideo 'flush (list 'bytes 1382400)))
