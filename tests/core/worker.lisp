;;;; worker.lisp - WORKER-MAP (src/core/worker.lisp) in 3 workers (ctil --workers 3).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The results and the output come back in item order, with the sharing of
;;;; each result. The items run in other processes: the count that the
;;;; function increments stays 0 in ctil. With *WORKERS* 1, WORKER-MAP is a
;;;; MAPCAR in ctil itself, and it is one in a worker (a map inside a map).
;;;; (tests/eval/circle.lisp tests the printer's labels and the reader's.)

(in-package :core)

(defvar *work-calls* 0)

(defun work (i)
  (incf *work-calls*)
  (format t "item ~D~%" i)
  (let* ((l (list i (* i i)))
         (g (make-symbol "G")))
    (list i l l (cons 'tail l) g g (format nil "s~D" i))))

(defun shared-p (r)
  "whether R holds the same list two times, and the same symbol two times"
  (list (eq (third r) (second (cdr r))) (eq (third r) (cdr (fourth r))) (eq (fifth r) (sixth r))))

(format t "workers: ~D~%" (worker-count))
(let ((rs (worker-map #'work '(1 2 3 4 5 6 7))))
  (let ((*print-circle* t))
    (format t "~S~%" (first rs)))
  (format t "~S~%" (mapcar #'first rs))
  (format t "shared: ~S~%" (mapcar #'shared-p rs))
  (format t "calls in ctil: ~D~%" *work-calls*))

;; more workers than items: one worker for each item
(format t "~S~%" (worker-map (lambda (i) (* i 10)) '(1 2)))
;; no items
(format t "~S~%" (worker-map #'work nil))
;; a map inside a map: a MAPCAR in the worker that meets it
(format t "~S~%" (worker-map (lambda (i) (list (worker-count) (worker-map (lambda (j) (* i j)) '(1 2 3))))
                             '(1 2 3 4)))

;; reduced worker share: *workers* 2 under --workers 3
(let ((*workers* 2))
  (format t "workers: ~D~%" (worker-count))
  (format t "~S~%" (worker-map (lambda (i) (* i 100)) '(1 2 3 4))))

;; *workers* 1: a MAPCAR in ctil
(let ((*workers* 1))
  (format t "workers: ~D~%" (worker-count))
  (format t "~S~%" (mapcar #'first (worker-map #'work '(8 9))))
  (format t "calls in ctil: ~D~%" *work-calls*))
