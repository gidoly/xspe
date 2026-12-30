;;;; targetlru_sample.lisp - sampling-only LRU survival, active-RT protection, and lost-read reporting (#3977).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(setq *print-pretty* nil)
(defvar *format* (tf-code (find-if (lambda (f) (and (/= (present-surface-vk-format (tf-code f)) 0)
                                                    (= (present-surface-depth-p (tf-code f)) 0)))
                                   (remove-if (function tf-host) *texfmts*))))

;; 1. Sampling-only survival: draw #x1000000 ONCE before frame 0, then sample it via present-sample-image
;;    each frame while 18 other targets per frame cycle across 400 addresses -> 0 frames lost.
(let ((p (make-present)) (turn 0) (gone 0))
  (present-reset-common p)
  (let ((hot-img (present-target p #x1000000 1280 720 *format*)))
    (dotimes (f 360)
      (dotimes (k 18)
        (present-target p (+ #x2000000 (* #x10000 turn)) 256 256 *format*)
        (setq turn (mod (+ turn 1) 400)))
      (let ((at (present-target-at p #x1000000)))
        (if (= at 0)
            (setq gone (+ gone 1))
            (present-sample-image p hot-img)))))
  (format t "sampled-only 18/frame: gone in ~D of 360 frames, ~D evicted~%" gone (pr-target-evicted p)))

;; 2. Active/bound render target protection: even when slot 0 is the oldest slot, binding it in
;;    pr-pass-color[0] prevents present-target-oldest from evicting it both while pr-pass-open = 1
;;    and after present-end-pass sets pr-pass-open = 0. Also verify all-slots-active fallback.
(let ((p (make-present)))
  (present-reset-common p)
  (dotimes (i (present-targets))
    (present-target p (+ #x3000000 (* #x10000 i)) 64 64 *format*))
  (let ((img0 (aref (pr-target-image p) 0)))
    (setf (pr-pass-open p) 1
          (pr-pass-count p) 1
          (aref (pr-pass-color p) 0) img0)
    (let ((pick-open (present-target-oldest p)))
      (setf (pr-pass-open p) 0)
      (let ((pick-closed (present-target-oldest p)))
        (format t "active slot 0 protected: open=~D closed=~D (expected 1 1)~%" pick-open pick-closed)))
    (setf (pr-pass-count p) 0
          (aref (pr-pass-color p) 0) 0)
    ;; All-slots-active fallback: if every slot holds an active image, fall back to the overall LRU slot (0).
    (setf (aref (pr-want-color p) 0) img0)
    (dotimes (i (present-targets))
      (setf (aref (pr-target-image p) i) img0))
    (let ((pick-fb (present-target-oldest p)))
      (format t "all-slots-active fallback: oldest picked=~D (expected 0)~%" pick-fb))
    (setf (aref (pr-want-color p) 0) 0)))

;; 3. Lost-read reporting: evicting a drawn-and-unsaved target records its address, and
;;    present-target-check-lost reports it once while counting every read.
(let ((p (make-present)))
  (present-reset-common p)
  (dotimes (i (present-targets))
    (present-target p (+ #x4000000 (* #x10000 i)) 64 64 *format*))
  (present-target-drawn p #x4000000 64 64 *format* 0)
  (present-target p #x9000000 64 64 *format*)
  (let ((r1 (present-target-check-lost p #x4000000))
        (r2 (present-target-check-lost p #x4000000))
        (r3 (present-target-check-lost p #x4010000)))
    (format t "lost-read hits: ~D ~D ~D, total lost-reads=~D~%" r1 r2 r3 (pr-target-lost-reads p))))
