;;;; missing.lisp - missing host image vs existing folder with no ExeFS modules (program-load-image).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :sys.horizon)

(defmacro show-load (what path)
  `(let* ((top *stage-top*)
          (n ,(length path))
          (p (stage-alloc n))
          (r 0))
     (declare (type u32 top n p) (type (signed-byte 32) r))
     (put-literal p ,path)
     (setq r (program-load-image p n))
     (setq *stage-top* top)
     (say 0 ,what " " (dec r))))

(define-entry main "main" ()
  (stage-reset)
  (show-load "missing-swf" "no-such.swf")
  (show-load "missing-exefs" "no-such-exefs")
  (show-load "missing-nro" "no-such.nro")
  (show-load "empty-exefs" "."))

#-ctil (main)
