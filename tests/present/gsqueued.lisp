;;;; gsqueued.lisp - the GS with the processor's memory and the host's side by side, for the tests of the queue between them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after the queue (src/sys/ps2/gsqueue.lisp) and before gsrules.lisp or gsalone.lisp. W writes a register of the GS.
;;;; What it draws goes to the queue, and the processor draws it into its own memory as well; APART compares the two.

(defpackage :gs-rules-test (:use :cl :core :isa.gs :present :gsvk))

(in-package :gs-rules-test)

(defvar *g* (make-gsm))
(defvar *newer* (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0) "pages that the processor's memory has newer")
(defvar *named* (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0) "pages that a primitive named since the last look")
(defvar *seed* #x2468ACE1)
(defun rnd (n) (setq *seed* (wrap 32 (+ (* *seed* 1664525) 1013904223))) (mod (ash *seed* -8) n))
(defun rnd32 () (logior (ash (rnd 65536) 16) (rnd 65536)))
(defun chance (n) (= (rnd n) 0))
(defun one-of (list) (nth (rnd (length list)) list))

(defun isa.gs::gs-written (g bp bw psm x0 y0 x1 y1) (declare (ignore g)) (gsvk-pages-of *newer* bp bw psm x0 y0 x1 y1 1) nil)
(defun sync ()
  (let ((p 0))
    (loop while (< p 512) do
      (if (= (aref *newer* p) 0) (incf p)
          (let ((q p)) (loop while (and (< q 512) (< (- q p) 128) (= (aref *newer* q) 1)) do (setf (aref *newer* q) 0) (incf q)) (gsvk-upload-pages *g* p (- q p)) (setq p q))))))

(defvar *had* nil "((rule or way) . primitives that had it)")
(defun had (what) (let ((e (assoc what *had* :test #'equal))) (if e (incf (cdr e)) (push (cons what 1) *had*))))
(defvar *left* 0 "primitives that the queue left to the processor")
(defun rules (kind-of isa program n)
  (dotimes (k n) (had (insn-name (nth (funcall kind-of (aref program k)) (isa-insn-list isa))))))
(defun isa.gs::gs-drawn-elsewhere (g)
  (sync)
  (let ((shown (gsvk-drawn)))
    (cond ((= (gsvk-draw g) 0) (incf *left*) 0)
          (t (gsvk-pages-needed *named*)
             (when (> (gsvk-drawn) shown)
               (had (list :way (gsvk::gv-banded gsvk::*gv*))) (when (= (gsvk::gv-snap gsvk::*gv*) 1) (had '(:copy)))
               (let ((attr (gd-attr *gd*)))
                 (rules 'core::gs-gs-row-nodes-kind 'isa.gs::gs-row *gs-row-program* (gs-row-program g attr))
                 (rules 'core::gs-gs-pixel-nodes-kind 'isa.gs::gs-pixel *gs-pixel-program* (gs-pixel-program g attr 1))))
             2))))
(defun isa.gs::gs-clut-loaded-elsewhere (g csm bp bw psm x y four base) (declare (ignore g)) (sync) (gsvk-clut-load csm bp bw psm x y four base) 2)

(defun apart (pages)
  "the words of PAGES, an array of 512 or nil for all of them, in which the two memories differ; the host's is mended"
  (let ((bad 0) (m (gsm-mem *g*)))
    (dotimes (p 512)
      (when (or (null pages) (= (aref pages p) 1))
        (unless (= (gsvk-read p 1) 0) (error "the host's memory was not read"))
        (let ((n 0)) (dotimes (i 2048) (unless (= (gsvk-word i) (aref m (+ (* 2048 p) i))) (incf n)))
          (when (> n 0) (incf bad n) (setf (aref *newer* p) 1)))
        (when pages (setf (aref pages p) 0))))
    bad))

(defvar *only* nil "the one register that STATE writes, or nil: all of them")
(defvar *written* (make-array 128 :element-type 'u64 :initial-element 0) "what each register was written with last")
(defun w (address value)
  (when (or (null *only*) (= *only* address)) (setf (aref *written* address) (wrap 64 value)) (gs-write *g* address (wrap 64 value))))
