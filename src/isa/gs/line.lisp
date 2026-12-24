;;;; line.lisp - a GS primitive's pixels in lines of 64, through the pixel's rules as loops (loops.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; GS-PRIM-PIXELS (prim.lisp) again, for a machine whose build wrote the loops. The pixels of a line do not see what the
;;;; others of it store. A texel is no such thing, since a texture that lies where the primitive draws is read from BEFORE.
;;;; What is left is a pixel that two of a line have in common, and a depth that lies where a colour is stored:
;;;;
;;;;   - Pixels of one row, less than 64 apart, have places of their own in every format, whatever FBW is.
;;;;   - Those of two rows have where the buffer is as wide as the primitive reaches and its rows do not go once around
;;;;     local memory (GS-ROWS-APART-P). Then a line goes on from one row to the next; else it ends with the row.
;;;;   - FRAME's and ZBUF's pages may meet: GS-APART-P says no, and the primitive is drawn a pixel at a time. So is a line,
;;;;     two of whose steps may be one pixel by a float's rounding, and a point, which is one.

(in-package :isa.gs)

(defun gs-page-rows (psm y1)
  "how many rows of pages a buffer of format PSM has down to the pixels' row Y1, that one not in it"
  (declare (type (unsigned-byte 8) psm) (type (unsigned-byte 32) y1))
  (case psm ((#x02 #x0A #x32 #x3A) (ash (+ y1 63) -6)) (t (ash (+ y1 31) -5))))

(defmacro with-gs-target ((g attr x1 y1 bw fbp fpsm zbp zpsm zte) &body body)
  `(let* ((ctx (gs-field PRIM ctxt ,attr)) (frame (greg frame ctx)) (zbuf (greg zbuf ctx)) (,zte (gs-field TEST zte (greg test ctx)))
          (,x1 (wrap 32 (max 0 (sext 32 (gsm-x1 ,g))))) (,y1 (wrap 32 (max 0 (sext 32 (gsm-y1 ,g))))) (,bw (gs-field FRAME fbw frame))
          (,fbp (gs-field FRAME fbp frame)) (,fpsm (gs-field FRAME psm frame)) (,zbp (gs-field ZBUF zbp zbuf)) (,zpsm (logior #x30 (gs-field ZBUF psm zbuf))))
     (declare (type (unsigned-byte 32) ,x1 ,y1) (ignorable ,x1 ,y1 ,bw ,fbp ,fpsm ,zbp ,zpsm ,zte))
     ,@body))

(defun gs-apart-p (g attr)
  "do FRAME's and ZBUF's pixels of the primitive that was set up lie in pages apart? Whole rows of pages, from the first on"
  (declare (type gsm g) (type (unsigned-byte 32) attr))
  (with-gs-target (g attr x1 y1 bw fbp fpsm zbp zpsm zte)
    (flet ((pages (psm) (declare (type (unsigned-byte 8) psm)) (+ (* (gs-page-rows psm y1) bw) (ash x1 -6) 1)))
      (or (= zte 0) (not (gs-pages-meet-p fbp (pages fpsm) zbp (pages zpsm)))))))

(defun gs-rows-apart-p (g attr)
  "has each pixel of that primitive, in all its rows, a place of its own? No is said of a format that FRAME does not name"
  (declare (type gsm g) (type (unsigned-byte 32) attr))
  (with-gs-target (g attr x1 y1 bw fbp fpsm zbp zpsm zte)
    (flet ((once (psm) (declare (type (unsigned-byte 8) psm)) (<= (* (gs-page-rows psm y1) bw) 512)))
      (and (<= x1 (* 64 bw)) (case fpsm ((#x00 #x01 #x02 #x0A #x30 #x31 #x32 #x3A) t) (t nil)) (once fpsm) (or (= zte 0) (once zpsm))))))

(defun gs-line-run (g n)
  "the line's first N pixels are drawn"
  (declare (type gsm g) (type (integer 0 64) n))
  (gs-loops-run g n)
  (let ((written 0))
    (declare (type (unsigned-byte 32) written))
    (dotimes (i n) (setq written (+ written (logand (gs-loops-at i keep) (gs-loops-at i wc)))))
    (setf (gsm-pixels g) (wrap 64 (+ (gsm-pixels g) written))))
  nil)

(defun gs-line-row (g from to values weighed)
  "the pixels FROM to before TO of the line are the row's that was worked out last: what is the same for all of it"
  (declare (type gsm g) (type (integer 0 64) from to) (type (unsigned-byte 32) values) (type (unsigned-byte 1) weighed))
  (macrolet ((fill (file slot &optional n)
               `(let ((v ,(if n `(aref (,slot g) ,n) `(,slot g))))
                  (loop for i from from below to do (setf (gs-loops-at i ,file ,@(when n (list n))) v))))
             (a-value (n) `(when (logbitp ,n values) (fill aq gsm-aq ,n) (fill ar gsm-ar ,n) (fill af gsm-af ,n))))
    (fill first gsm-first)
    (a-value 0) (a-value 1) (a-value 2) (a-value 3) (a-value 4) (a-value 5) (a-value 6)
    (when (= weighed 1)
      (fill ew gsm-ew 0) (fill ew gsm-ew 1) (fill ew gsm-ew 2)
      (fill w gsm-w 0) (fill w gsm-w 1) (fill w gsm-w 2)))
  nil)

(defun gs-prim-pixels (g attr rows words)
  (declare (type gsm g) (type (unsigned-byte 32) attr rows words))
  (let ((kind (gs-field PRIM prim attr)))
    (if (or (< kind 3) (not (gs-apart-p g attr)) (= (gs-loops-load g *gs-pixel-program* (min words 48)) 0))
        (gs-one-by-one g rows words)
        (let ((n 0) (on (if (gs-rows-apart-p g attr) 1 0)) (sprite-t (if (and (= kind 6) (= (gs-field PRIM tme attr) 1)) 1 0)) (values (gs-values g attr))
              (weighed (if (or (= (gs-field PRIM fge attr) 1) (and (= (gs-field PRIM tme attr) 1) (= (gs-field PRIM fst attr) 0))) 1 0)))
          (declare (type (integer 0 64) n) (type (unsigned-byte 1) on sprite-t weighed) (type (unsigned-byte 32) values))
          (when (= sprite-t 1) (setq values (logior values #b1000000)))
          (do-gs-runs (g rows y first past)
            (let ((x first))
              (declare (type (signed-byte 32) x))
              (loop while (< x past) do
                (let ((to (min 64 (+ n (- past x)))))
                  (declare (type (integer 0 64) to))
                  (loop for i from n below to do (setf (gs-loops-at i x) (wrap 32 x) (gs-loops-at i y) (wrap 32 y)) (setq x (+ x 1)))
                  (gs-line-row g n to values weighed)
                  (setq n to)
                  (when (= n 64) (gs-line-run g 64) (setq n 0)))))
            (when (and (= on 0) (> n 0)) (gs-line-run g n) (setq n 0)))
          (when (> n 0) (gs-line-run g n)))))
  nil)
