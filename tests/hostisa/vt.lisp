;;;; vt.lisp - the Apple VideoToolbox + Metal media back end's command table (src/hostisa/media/vt.lisp) read
;;;; back and priced: CPU framing/submit/zero-copy Metal bind apart from the Apple Media Engine's decode.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defun vt-size-cost (cmd size which)
  (getf (cdr (assoc size (hostcmd-prop 'vt-metal cmd :cost-by-size))) which))

(dolist (c '((qvga 1100) (hd720 13000)))
  (destructuring-bind (size bytes) c
    (let* ((stage (hostcmd-cpu 'vt-metal 'stage (list 'bytes bytes)))
           (frame (hostcmd-cpu 'vt-metal 'frame-avcc (list 'bytes bytes)))
           (submit (vt-size-cost 'submit size :cpu))
           (bind (hostcmd-cpu 'vt-metal 'bind-metal nil))
           (engine (vt-size-cost 'engine size :gpu))
           (cpu (+ stage frame submit bind)))
      (format t "~(~a~): CPU stage ~d + frame ~d + submit ~d + bind ~d = ~d ns; engine ~d ns; zero-copy~%"
              size stage frame submit bind cpu engine))))
(format t "submit ~(~a~) gives ~(~a~); wait ~(~a~) takes ~(~a~)~%"
        (hostcmd-prop 'vt-metal 'submit :kind) (hostcmd-prop 'vt-metal 'submit :gives)
        (hostcmd-prop 'vt-metal 'wait :kind) (hostcmd-prop 'vt-metal 'wait :takes))
(format t "decode splits: ~(~a~)~%" (mapcar #'car (hostcmd-prop 'vt-metal 'decode :splits)))
(format t "flush splits: ~(~a~), ~d ns CPU~%" (mapcar #'car (hostcmd-prop 'vt-metal 'flush :splits))
        (hostcmd-cpu 'vt-metal 'flush nil))
