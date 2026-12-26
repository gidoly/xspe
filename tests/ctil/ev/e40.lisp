;;;; e40.lisp - #. read-time evaluation and *read-eval* nil refusal
(defconstant +re-base+ 40)
(defun re-add (x) (+ x 2))
(print (list #.(+ +re-base+ 2) #.(re-add +re-base+) #-ctil #.(error "skipped")))
(setq *read-eval* nil)
(print #.(+ 1 2))
