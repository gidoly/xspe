;;;; lines.lisp - the rules of a 2D pixel as loops over a line (src/isa/nds2d/loops.lisp) against the line's own code,
;;;; on the random states of pixel.lisp: every pixel of a few lines of each.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.nds2d)

(declaim (type (simple-array u32 (256)) *by-loops*))
(defvar *by-loops* (make-array 256 :element-type 'u32 :initial-element 0))

(defvar *o* (make-p2o))
(declaim (type (simple-array u32 (1280)) *objects*))
(defvar *objects* (make-array 1280 :element-type 'u32 :initial-element 0))
(defun crowd (y)
  "half of the objects near line Y and on the screen, so that they lie over one another"
  (declare (type u32 y))
  (dotimes (i 256)
    (when (= (judge-below 2) 0)
      (let ((at (* 8 i)))
        (declare (type u32 at))
        (setf (aref *or* at) (wrap 8 (- y (judge-below 24))) (aref *or* (+ at 2)) (judge-below 200)
              (aref *or* (+ at 3)) (logand (aref *or* (+ at 3)) #xFE)))))
  nil)

(defun objects-line (y)
  "line Y of the objects by the loops -> how many of its dots differ from E2D-OBJECTS'"
  (declare (type u32 y))
  (let ((e (engine)) (wrong 0))
    (declare (type e2d e) (type u32 wrong))
    (crowd y)
    (p2o-bind *o* e)
    ;; the colours and alphas that no object writes stay from the line before: both begin from the same
    (dotimes (i 256) (setf (aref (e2d-o-col e) i) 0 (aref (e2d-o-alpha e) i) 0))
    (p2o-line *o* e y)
    (dotimes (x 256)
      (setf (aref *objects* x) (aref (e2d-o-col e) x) (aref *objects* (+ 256 x)) (aref (e2d-o-prio e) x)
            (aref *objects* (+ 512 x)) (aref (e2d-o-kind e) x) (aref *objects* (+ 768 x)) (aref (e2d-o-alpha e) x)
            (aref *objects* (+ 1024 x)) (aref (e2d-o-win e) x)))
    (dotimes (i 256) (setf (aref (e2d-o-col e) i) 0 (aref (e2d-o-alpha e) i) 0))
    (kind-case e (e2d-objects-agb e y) (e2d-objects e y))
    (dotimes (x 256)
      (unless (and (= (aref *objects* x) (aref (e2d-o-col e) x)) (= (aref *objects* (+ 256 x)) (aref (e2d-o-prio e) x))
                   (= (aref *objects* (+ 512 x)) (aref (e2d-o-kind e) x)) (= (aref *objects* (+ 768 x)) (aref (e2d-o-alpha e) x))
                   (= (aref *objects* (+ 1024 x)) (aref (e2d-o-win e) x)))
        (setq wrong (+ wrong 1))))
    wrong))

(defun loops-line (y wide)
  "line Y of the state by the loops -> how many of its WIDE pixels differ from the engine's own"
  (declare (type u32 y wide))
  (let ((p *p2*) (e (engine)) (wrong 0))
    (declare (type u32 wrong) (type e2d e))
    ;; first the loops, since E2D-LINE moves the rotated backgrounds' points on; the objects' line is the same for both
    (kind-case e (e2d-objects-agb e y) (e2d-objects e y))
    (p2-compose p e y)
    (dotimes (x wide) (setf (aref *by-loops* x) (aref (e2d-shown e) x)))
    (e2d-line e y)
    (dotimes (x wide) (unless (= (aref *by-loops* x) (aref (e2d-shown e) x)) (setq wrong (+ wrong 1))))
    wrong))

(define-entry main "main" ()
  (fill-memories)
  (let ((wrong 0) (seen 0))
    (declare (type u32 wrong seen))
    (dotimes (s 384)
      (let ((engine (mod s 3)))
        (some-state engine)
        (dotimes (l 2)
          (let ((wide (if (= engine 2) 240 256)))
            (let ((y (judge-below (if (= engine 2) 160 192))))
              (declare (type u32 y))
              (setq wrong (+ wrong (loops-line y wide) (objects-line y)) seen (+ seen wide)))))))
    (host-write-string "nds2d-lines: ") (host-write-udec seen) (host-write-string " pixels, ") (host-write-udec wrong) (host-write-string " differ") (host-newline)
    (if (= wrong 0) 0 1)))
