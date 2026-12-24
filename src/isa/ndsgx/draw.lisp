;;;; draw.lisp - the processor draws the DS's 3D picture by its rules: a polygon (prim.lisp, pixel.lisp), and the passes over all of it (pass.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; GX-RENDER (render.lisp) says a polygon in the abstract state and calls GX-POLYGON. Its pixels go row after row, each
;;;; through the polygon's program; no pixel of a polygon reads what another one of it stores, so their order does not
;;;; matter, and a machine that has the program as loops over lines of pixels (line.lisp) defines PX-DRAW-PART and
;;;; GX-PASS-RUN again.

(in-package :isa.ndsgx)

(defun px-take (p)
  "the polygon of P's abstract state: its vertices"
  (declare (type prim p))
  (let ((gfx (gx-gfx p)))
    (setf (prim-corners p) (gs immediate count))
    (dotimes (i (gs immediate count))
      (setf (aref (prim-vx p) i) (wrap 9 (gs immediate i x)) (aref (prim-vy p) i) (wrap 8 (gs immediate i y))
            (aref (prim-vz p) i) (wrap 24 (gs immediate i z)) (aref (prim-vw p) i) (wrap 16 (gs immediate i w))
            (aref (prim-vc p) i) (logand (gs immediate i color) #xFFFFFF)
            (aref (prim-vs p) i) (wrap 16 (gs immediate i u)) (aref (prim-vt p) i) (wrap 16 (gs immediate i v)))))
  nil)

(defmacro do-px-pixels ((p swap x y) &body body)
  "BODY at each pixel X, Y of the polygon that PX-SETUP made, within the picture"
  (let ((past (gensym "PAST")))
    `(loop for ,y from (prim-row0 ,p) below (min (prim-row1 ,p) 192) do
       (px-row-run ,p ,swap ,y)
       (let ((,past (min (+ (pixel-left ,p) (pixel-len ,p)) 256)))
         (declare (type u32 ,past))
         (loop for ,x from (pixel-left ,p) below ,past do (progn ,@body))))))

(defun px-draw-pixel (p x y)
  "the pixel X, Y through its program, and counted"
  (declare (type prim p) (type u32 x y))
  (setf (pixel-x p) x (pixel-y p) y (pixel-keep p) 1)
  (dotimes (k (pixel-steps p)) (px-step p (aref (pixel-program p) k)))
  (setf (gx-pixels p) (wrap 64 (+ (gx-pixels p) (pixel-keep p))))
  nil)

(defun px-draw-one-by-one (p swap)
  (declare (type prim p) (type u32 swap))
  (do-px-pixels (p swap x y) (px-draw-pixel p x y))
  nil)

(declaim (notinline px-draw-part))
(defun px-draw-part (p swap)
  "the pixels of the polygon that PX-SETUP made"
  (declare (type prim p) (type u32 swap))
  (px-draw-one-by-one p swap))

(defun px-polygon (p i)
  "polygon I of polygon RAM, which the abstract state has, into the picture"
  (declare (type prim p) (type u32 i))
  (let* ((attr (aref (gx-p-attr p) i)) (wbuf (bit-field (aref (gx-p-flags p) i) 6 1)) (swap (ash wbuf 1)))
    (declare (type u32 attr wbuf swap))
    (setf (pixel-pltt-base p) (aref (gx-p-pal p) i) (pixel-tolerance p) (if (= wbuf 1) #xFF #x200)
          (gx-draws p) (wrap 64 (+ (gx-draws p) 1)))
    (px-take p)
    (px-assemble p attr (aref (gx-p-texp p) i) swap)
    (px-setup-run p swap)
    (px-draw-part p swap))
  nil)

(defun pass-one-by-one (p)
  "the program of a pass over all pixels of the picture"
  (declare (type prim p))
  (dotimes (y 192)
    (dotimes (x 256)
      (setf (pixel-x p) x (pixel-y p) y)
      (dotimes (k (pixel-steps p)) (pass-step p (aref (pixel-program p) k)))))
  nil)

(declaim (notinline gx-pass-run))
(defun gx-pass-run (p) (declare (type prim p)) (pass-one-by-one p) nil)

(defun px-pass (p end)
  "the picture before the first polygon, or after the last one: END 1"
  (declare (type prim p) (type u8 end))
  (if (= end 1) (pass-assemble-end p) (pass-assemble-rear p))
  (when (> (pixel-steps p) 0) (gx-pass-run p))
  nil)

;;; a polygon and a pass. The tests' judge takes the place of both (tests/isa/ndsgx/before.lisp)
(declaim (notinline gx-polygon gx-pass))
(defun gx-polygon (p i) (declare (type prim p) (type u32 i)) (px-polygon p i) nil)
(defun gx-pass (p end) (declare (type prim p) (type u8 end)) (px-pass p end) nil)
