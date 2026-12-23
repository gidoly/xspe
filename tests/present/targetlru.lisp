;;;; targetlru.lisp - the table of render targets when it is full: which one gives way, and what is said of it (#3977).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; On the reference hosts, without a GPU. A frame draws one target first, then others, taken in turn from 400 addresses, and
;;;; samples the first one last.

(in-package :present)

(setq *print-pretty* nil)
(defvar *format* (tf-code (find-if (lambda (f) (and (/= (present-surface-vk-format (tf-code f)) 0)
                                                    (= (present-surface-depth-p (tf-code f)) 0)))
                                   (remove-if (function tf-host) *texfmts*))))

(defun frames (others)
  "360 frames with OTHERS other targets each -> in how many the first target was gone when it was sampled"
  (let ((p (make-present)) (turn 0) (gone 0))
    (present-reset-common p)
    (dotimes (f 360)
      (present-target p #x1000000 1280 720 *format*)
      (dotimes (k others)
        (present-target p (+ #x2000000 (* #x10000 turn)) 256 256 *format*)
        (setq turn (mod (+ turn 1) 400)))
      (when (= (present-target-at p #x1000000) 0) (setq gone (+ gone 1))))
    (format t "~D others a frame: gone in ~D of 360 frames, ~D put out~%" others gone (pr-target-evicted p))))
(frames 4)
(frames 18)

;; the table's cursor is in the keys of what was resolved for a pass: each target that gives way moves it
(let ((p (make-present)) (was 0) (same 0))
  (present-reset-common p)
  (dotimes (i (present-targets)) (present-target p (+ #x2000000 (* #x10000 i)) 64 64 *format*))
  (present-target-drawn p #x2000000 64 64 *format* 0)
  (present-target-drawn p #x2010000 64 64 *format* 0)
  (dotimes (i 6)
    (setq was (pr-target-next p))
    (present-target p (+ #x9000000 (* #x10000 i)) 64 64 *format*)
    (when (= was (pr-target-next p)) (setq same (+ same 1))))
  (format t "six more: ~D put out, ~D of them drawn and not written back; the cursor stood still ~D times~%"
          (pr-target-evicted p) (pr-target-lost p) same))
