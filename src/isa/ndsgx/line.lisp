;;;; line.lisp - the DS's 3D picture in lines of 64 pixels, through its rules as loops (loops.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; PX-DRAW-PART and GX-PASS-RUN (draw.lisp) again, for a machine whose build wrote the loops. A polygon's line goes on from one
;;;; row to the next. Its pixels each have a place of their own in the picture, and a pass reads at another place only what it
;;;; does not store, so what a line's pixels do not see of one another's is nothing. A shadow polygon, whose rules store the
;;;; stencil and read it again, is refused by PX-LOOPS-LOAD and drawn a pixel at a time.

(in-package :isa.ndsgx)

(defun px-line-run (p n)
  "the line's first N pixels are drawn"
  (declare (type prim p) (type (integer 0 64) n))
  (dotimes (i n) (setf (px-loops-at i keep) 1))
  (px-loops-run p n)
  (let ((drawn 0))
    (declare (type u32 drawn))
    (dotimes (i n) (setq drawn (+ drawn (px-loops-at i keep))))
    (setf (gx-pixels p) (wrap 64 (+ (gx-pixels p) drawn))))
  nil)

(defmacro line-fill (from to &rest places)
  "the pixels FROM to before TO of the line have each of PLACES' values, (FILE NUMBER VALUE)"
  `(progn ,@(loop for (file number value) in places
                  collect `(let ((v ,value))
                             (loop for i from ,from below ,to do (setf (px-loops-at i ,file ,@(when number (list number))) v))))))

(defun px-line-row (p y from to)
  "the pixels FROM to before TO of the line are row Y's: what is the same for the whole row"
  (declare (type prim p) (type u32 y) (type (integer 0 64) from to))
  (line-fill from to (y nil y) (left nil (pixel-left p)) (len nil (pixel-len p)) (rim nil (pixel-rim p)))
  (macrolet ((ends (file slot n)
               `(line-fill from to ,@(loop for k below n collect `(,file ,k (aref (,slot p) ,k))))))
    (ends end-w pixel-end-w 2) (ends end-z pixel-end-z 2) (ends end-c pixel-end-c 6)
    (when (= (pixel-textured p) 1) (ends end-t pixel-end-t 4)))
  nil)

(defun px-draw-part (p swap)
  (declare (type prim p) (type u32 swap))
  (if (= (px-loops-load p (pixel-program p) (pixel-steps p)) 0)
      (px-draw-one-by-one p swap)
      (let ((n 0))
        (declare (type (integer 0 64) n))
        (loop for y from (prim-row0 p) below (min (prim-row1 p) 192) do
          (px-row-run p swap y)
          (let ((x (pixel-left p)) (past (min (+ (pixel-left p) (pixel-len p)) 256)))
            (declare (type u32 x past))
            (loop while (< x past) do
              (let ((to (min 64 (+ n (- past x)))))
                (declare (type (integer 0 64) to))
                (loop for i from n below to do (setf (px-loops-at i x) x) (setq x (+ x 1)))
                (px-line-row p y n to)
                (setq n to)
                (when (= n 64) (px-line-run p 64) (setq n 0))))))
        (when (> n 0) (px-line-run p n))))
  nil)

(defun gx-pass-run (p)
  (declare (type prim p))
  (if (= (pass-loops-load p (pixel-program p) (pixel-steps p)) 0)
      (pass-one-by-one p)
      (dotimes (y 192)
        (dotimes (k 4)
          (dotimes (i 64) (setf (pass-loops-at i x) (+ (* 64 k) i) (pass-loops-at i y) y))
          (pass-loops-run p 64))))
  nil)
