;;;; line.lisp - a guest's line as two triangles, for a GPU host with no line of the guest's rule.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A GPU host that draws triangles only by its own rule (the Voodoo, the PICA200) draws a guest's line
;;;; (PRIMITIVE TOPOLOGY line-list: the PS1's, stepped by its own line rule) as a parallelogram one
;;;; pixel across the line's minor axis, its last pixel included: two triangles. Their pixels are not
;;;; the guest's line steps; each presenter counts every line it draws so as an approximation (the
;;;; maintainer chose (a) for G: the PICA does as the Voodoo, one mechanism).
;;;;
;;;;   (present-line-triangles x0 y0 x1 y1)  -> the six vertices in *LINE-X* *LINE-Y*, and in *LINE-END*
;;;;                                           which end's colour each takes (0 the first, 1 the second)

(in-package :present)

(declaim (type (simple-array s32 (6)) *line-x* *line-y*) (type (simple-array u8 (6)) *line-end*))
(defvar *line-x* (make-array 6 :element-type 's32 :initial-element 0))
(defvar *line-y* (make-array 6 :element-type 's32 :initial-element 0))
(defvar *line-end* (make-array 6 :element-type 'u8 :initial-element 0))

(defmacro line-vertex (i x y end)
  `(setf (aref *line-x* ,i) ,x (aref *line-y* ,i) ,y (aref *line-end* ,i) ,end))

(defun present-line-triangles (x0 y0 x1 y1)
  "the line (X0, Y0) - (X1, Y1) as the parallelogram one pixel across its minor axis, its last pixel
   included: triangles (0 1 2) and (3 4 5) of *LINE-X* *LINE-Y* *LINE-END*"
  (declare (type s32 x0 y0 x1 y1))
  (if (>= (abs (- x1 x0)) (abs (- y1 y0)))
      (let ((e (if (>= x1 x0) 1 -1)))
        (declare (type s32 e))
        (line-vertex 0 x0 y0 0) (line-vertex 1 (+ x1 e) y1 1) (line-vertex 2 (+ x1 e) (+ y1 1) 1)
        (line-vertex 3 x0 y0 0) (line-vertex 4 (+ x1 e) (+ y1 1) 1) (line-vertex 5 x0 (+ y0 1) 0))
      (let ((e (if (>= y1 y0) 1 -1)))
        (declare (type s32 e))
        (line-vertex 0 x0 y0 0) (line-vertex 1 x1 (+ y1 e) 1) (line-vertex 2 (+ x1 1) (+ y1 e) 1)
        (line-vertex 3 x0 y0 0) (line-vertex 4 (+ x1 1) (+ y1 e) 1) (line-vertex 5 (+ x0 1) y0 0)))
  nil)
