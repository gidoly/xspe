;;;; hostisa.lisp - verify src/hostisa/gpu/d3dkmt_nv.lisp hostisa table commands and dependencies.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(let ((h (assoc 'd3dkmt-nv *hostisas*)))
  (unless h
    (error "d3dkmt-nv hostisa not registered"))
  (format t "hostisa ~(~a~) row ~s clock ~(~a~)~%"
          (car h) (getf (cdr h) :row) (getf (cdr h) :clock))
  (dolist (cmd '(query-adapter-info escape submit-command wait-sync))
    (format t "~(~a~): kind ~(~a~) on ~(~a~) reads ~(~s~) writes ~(~s~) gives ~(~s~) takes ~(~s~)~%"
            cmd
            (hostcmd-prop 'd3dkmt-nv cmd :kind)
            (hostcmd-prop 'd3dkmt-nv cmd :on)
            (hostcmd-prop 'd3dkmt-nv cmd :reads)
            (hostcmd-prop 'd3dkmt-nv cmd :writes)
            (hostcmd-prop 'd3dkmt-nv cmd :gives)
            (hostcmd-prop 'd3dkmt-nv cmd :takes))))
