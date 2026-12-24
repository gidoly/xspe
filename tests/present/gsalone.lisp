;;;; gsalone.lisp - primitives that the GS's queue draws by themselves, many in a row, against the processor.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A line, a primitive whose depth lies in another row of its own pages, and one that has colour and depth on one page are not
;;;; put into a batch (src/sys/ps2/gsqueue.lisp). Here their records are written in place, as a card has them, with room for a few
;;;; (*SWG-RECS-BYTES*, src/present/swgrvraster.lisp), and nothing batched is drawn between them: each has to ask for its room
;;;; itself. The lines are blended and end at the middle between two pixels, where two steps of a line can be one pixel, and are
;;;; long, so that their order shows: of short ones no two steps met.

(in-package :gs-rules-test)

(setq present::*swg-recs-bytes* 4096 present::*swg-recs-states* 1024)
(present-open 64 64 2)
(unless (= (gsvk-open) 0) (error "the GS's memory was not opened"))
(gs-reset *g*)
(let ((m (gsm-mem *g*))) (dotimes (i 1048576) (setf (aref m i) (rnd32))))
(dotimes (p 512) (setf (aref *newer* p) 1))

(defun buffers (width depth-page test)
  "FRAME at page 0, WIDTH pages wide, ZBUF at DEPTH-PAGE or none, both of 32 bits, the depth's TEST, and what else a primitive needs"
  (w #x1A 1) (w #x4C (ash width 16)) (w #x4E (if depth-page depth-page (logior 300 (ash 1 32))))
  (w #x47 (logior (ash 1 16) (ash test 17))) (w #x42 #x44) (w #x40 (logior (ash (- (* 64 width) 1) 16) (ash 127 48)))
  (w #x18 (logior (ash 2048 4) (ash (ash 2048 4) 32))) (w #x46 1) (w #x45 0) (w #x4A 0) (w #x49 0) (w #x22 0))
(defun vertex (x y)
  "in sixteenths of a pixel"
  (w #x01 (logior (rnd32) (ash (f32-bits 1.0) 32)))
  (w #x05 (logior (+ (* 16 2048) x) (ash (+ (* 16 2048) y) 16) (ash (rnd32) 32))))
(defun near (at n) "the middle between two pixels, one of N from AT" (+ 8 (* 16 (+ at (rnd n)))))

(defvar *wrong* 0)
(defun several (name way n one)
  "N primitives that ONE draws, in a frame of their own, all to be drawn by WAY (GSVK-BANDED)"
  (setq *had* nil present::*swg-recs-full* 0)
  (setq present::*swg-recs-begun* 0)
  (let ((words 0))
    (dotimes (i n) (funcall one) (when (= (mod i 8) 7) (incf words (apart *named*))))
    (let ((so (or (cdr (assoc (list :way way) *had* :test #'equal)) 0)))
      (format t "~A: ~D of ~D by themselves, the room was full ~D times, words apart ~D~%" name so n present::*swg-recs-full* words)
      (when (or (/= so n) (= present::*swg-recs-full* 0) (> words 0)) (incf *wrong*)))))

(buffers 4 nil 1)
(several "lines, blended" 0 24
         (lambda () (w #x00 (logior 1 (ash (rnd 2) 3) 64)) (vertex (near 0 200) (near 0 120)) (vertex (near 0 200) (near 0 120))))
(buffers 1 1 2)
(several "triangles whose depth is a row of pages below" 1 8
         (lambda () (w #x00 (logior 3 8)) (vertex (near 0 12) (near 24 6)) (vertex (near 0 12) (near 34 8)) (vertex (near 0 12) (near 34 8))))
(buffers 2 0 2)
(several "sprites with colour and depth on the same pages" 2 8
         (lambda () (w #x00 6) (vertex (near 56 6) (near 0 6)) (vertex (near 66 6) (near 8 6))))
(buffers 2 1 2)
(several "triangles with depth on the page beside" 3 8
         (lambda () (w #x00 (logior 3 8)) (vertex (near 54 8) (near 0 6)) (vertex (near 68 8) (near 0 10)) (vertex (near 60 8) (near 6 6))))
(let ((rest (apart nil)))
  (format t "records without a place ~D; words apart in all of local memory ~D~%" present::*swg-recs-refused* rest)
  (when (or (> *wrong* 0) (> (+ present::*swg-recs-refused* rest *left*) 0)) (error "not all as wanted")))
(present-close)
