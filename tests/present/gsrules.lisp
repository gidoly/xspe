;;;; gsrules.lisp - random primitives of the GS by its own rules as one shader (GS-BATCH, src/isel/guest-gs.lisp), against the processor.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; On a host that runs without a card (loaded before this), through the whole queue (src/sys/ps2/gsqueue.lisp). Local memory is
;;;; random. A primitive is a point, a line, a triangle or a sprite of any attributes, sent as register writes; the registers of
;;;; its context change before some of them, all or one, and FRAME, ZBUF and the texture have any format, and pages that are often
;;;; the same.
;;;; The processor draws each into its memory (src/isa/gs/prim.lisp), and the queue into the host's. After every few of them, so
;;;; that a dispatch has more than one, all pages that they name are compared, and at the end the whole of local memory: 0 words
;;;; may be apart, since this host's floats are the processor's.
;;;;
;;;; The test counts the rules that the primitives had, a row's and a pixel's, and the ways that the queue has to draw one, and
;;;; fails where one of them was never there.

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

;;; ---- a random state and primitive --------------------------------------------------------------------------

(defvar *only* nil "the one register that STATE writes, or nil: all of them")
(defvar *written* (make-array 128 :element-type 'u64 :initial-element 0) "what each register was written with last")
(defun w (address value)
  (when (or (null *only*) (= *only* address)) (setf (aref *written* address) (wrap 64 value)) (gs-write *g* address (wrap 64 value))))
(defun fbits (lo hi) (f32-bits (+ (float lo 1.0) (/ (float (rnd (* 1000 (- hi lo))) 1.0) 1000.0))))

(defvar *pages* '(0 1 2 3 9 64 65 130 511))
(defvar *tall* nil "the depth lies a row of pages below the colour, for primitives of more than one such row: they are drawn row by row")
(defun state ()
  (let ((fpsm (if (chance 6) (one-of '(#x30 #x31 #x32 #x3A #x13 #x14 #x1B #x24 #x2C #x03)) (one-of '(#x00 #x01 #x02 #x0A))))
        (zpsm (one-of '(0 1 2 10))) (tpsm (one-of '(#x00 #x01 #x02 #x0A #x13 #x14 #x1B #x24 #x2C #x30 #x32))) (frame (one-of *pages*)) (width 0))
    (setq *tall* (chance 6) width (if *tall* 1 (+ 1 (rnd 3))))
    (when *tall* (setq zpsm (logand fpsm 2)))
    (w #x1A 1)
    (w #x4C (logior frame (ash width 16) (ash fpsm 24) (ash (if (chance 6) (rnd32) 0) 32)))
    (w #x4E (logior (cond (*tall* (mod (+ frame 1) 512)) ((chance 5) frame) (t (one-of *pages*))) (ash zpsm 24) (ash (if (chance 4) 1 0) 32)))
    (w #x47 (logior (if (chance 4) (logior 1 (ash (rnd 8) 1) (ash (rnd 256) 4) (ash (rnd 4) 12)) 0) (if (chance 5) (logior (ash 1 14) (ash (rnd 2) 15)) 0)
                    (ash (if (chance 4) 0 1) 16) (ash (+ 1 (rnd 3)) 17)))
    (w #x42 (logior (rnd 256) (ash (rnd 256) 32)))
    (w #x06 (logior (* 32 (cond ((chance 6) frame) ((chance 6) (one-of *pages*)) (t (one-of '(300 301 340))))) (if (chance 3) (rnd 32) 0) (ash (+ 1 (rnd 2)) 14) (ash tpsm 20) (ash (+ 3 (rnd 4)) 26) (ash (+ 3 (rnd 4)) 30)
                    (ash (rnd 2) 34) (ash (rnd 4) 35) (ash (* 32 (+ 200 (rnd 8))) 37) (ash (one-of '(0 2)) 51) (ash (if (>= (logand tpsm 7) 3) (rnd 16) 0) 56) (ash (if (chance 3) 0 1) 61)))
    (w #x14 (ash (rnd 2) 5))
    (w #x08 (logior (rnd 4) (ash (rnd 4) 2) (ash (rnd 64) 4) (ash (rnd 64) 14) (ash (rnd 64) 24) (ash (rnd 64) 34)))
    (w #x40 (if (or *tall* (chance 2)) (logior 0 (ash 63 16) (ash 0 32) (ash (if *tall* 140 63) 48)) (logior (rnd 8) (ash (+ 20 (rnd 40)) 16) (ash (rnd 8) 32) (ash (+ 20 (rnd 40)) 48))))
    (w #x18 (logior (ash 2048 4) (ash (ash 2048 4) 32)))
    (w #x3B (logior (rnd 256) (ash (rnd 2) 15) (ash (rnd 256) 32))) (w #x3D (rnd #x1000000)) (w #x4A (if (chance 5) 1 0))
    (w #x45 (rnd 2)) (w #x44 (logior (ash (rnd32) 32) (rnd32))) (w #x46 (if (chance 4) 0 1)) (w #x49 (if (chance 4) 1 0))
    (w #x22 (if (chance 6) (+ 2 (rnd 2)) 0))))

(defvar *attributes* 0)
(defvar *near* nil "where the next primitive's texels are: nil anywhere, :LAST where the last one was drawn, :ITSELF where it is")
(defvar *last* '(0 . 0))
(defun change ()
  "one register of the state gets another value, so that what is drawn next can go into the batch of what was drawn before: the
   colour's format on its page, the colours of an indexed texture alone, or a register as STATE makes it"
  (case (rnd 5)
    (0 (w #x4C (dpb (one-of '(#x00 #x01 #x02 #x0A)) (byte 6 24) (aref *written* #x4C))))
    (1 (w #x06 (dpb 1 (byte 3 61) (dpb (* 32 (+ 200 (rnd 8))) (byte 14 37) (aref *written* #x06)))))
    (2 ;; what was just drawn is a texture in its own format, with the texels where the last primitive was, or it is drawn on
       ;; itself, with those under the primitive
       (let ((frame (aref *written* #x4C)))
         (setq *near* (if (chance 2) :itself :last))
         (when (eq *near* :last) (w #x4C (dpb (one-of *pages*) (byte 9 0) frame)))
         (w #x06 (dpb (ldb (byte 6 24) frame) (byte 6 20)
                      (dpb (ldb (byte 6 16) frame) (byte 6 14) (dpb (* 32 (ldb (byte 9 0) frame)) (byte 14 0)
                                                                      (dpb #x66 (byte 8 26) (aref *written* #x06)))))))) ; 64 x 64
    (t (setq *only* (one-of '(#x47 #x42 #x4E #x06 #x08 #x14 #x40 #x3B #x3D #x4A #x46 #x49 #x45))) (state) (setq *only* nil))))

(defun primitive ()
  (when (chance 2) (setq *attributes* (logior (ash (rnd 64) 3) (ash (rnd 2) 8))))
  (let ((kind (one-of '(0 1 2 3 3 3 3 4 5 6 6 6))) (x (rnd 40)) (y (rnd 56)) (wide (if (chance 8) 50 (+ 2 (rnd 14)))) (high (cond (*tall* 90) ((chance 8) 40) (t (+ 2 (rnd 10))))))
    (w #x00 (logior kind *attributes* (if *near* #x110 0)))
    (dotimes (i (case kind (0 1) ((1 2 6) 2) (t 3)))
      (w #x01 (logior (rnd32) (ash (fbits 1 4) 32)))
      (w #x02 (logior (fbits 0 2) (ash (fbits 0 2) 32)))
      (w #x03 (if *near*
                  (let ((at (if (eq *near* :last) *last* (cons x y))))
                    (logior (* 16 (+ (car at) (rnd 14))) (ash (* 16 (+ (cdr at) (rnd 14))) 16)))
                  (logior (rnd #x400) (ash (rnd #x400) 16))))
      (w #x0A (ash (rnd 256) 56))
      (w #x05 (logior (+ (* 16 (+ 2048 x (rnd wide))) (if (chance 3) 0 (rnd 16))) (ash (+ (* 16 (+ 2048 y (rnd high))) (if (chance 3) 0 (rnd 16))) 16)
                      (ash (if (chance 3) (rnd #x1000000) (rnd32)) 32))))
    (setq *last* (cons x y) *near* nil)))

(defconstant +primitives+ 160)
(present-open 64 64 2)
(unless (= (gsvk-open) 0) (error "the GS's memory was not opened"))
(gs-reset *g*)
(let ((m (gsm-mem *g*))) (dotimes (i 1048576) (setf (aref m i) (if (chance 5) 0 (rnd32)))))
(dotimes (p 512) (setf (aref *newer* p) 1))
(let ((wrong 0) (words 0))
  (dotimes (n +primitives+)
    (cond ((= (mod n 8) 0) (state)) ((/= (rnd 3) 0) (change)))
    (primitive)
    (when (= (mod n 8) 7)
      (let ((d (apart *named*))) (when (> d 0) (incf wrong) (incf words d) (when (< wrong 8) (format t "after primitive ~D: ~D words apart~%" n d))))))
  (let ((rest (apart nil)))
    (format t "~D primitives, ~D of them drawn there in ~D dispatches, ~D in bands, ~D page by page or pixel by pixel, ~D from a copy of their pages, ~D left to the processor~%"
            +primitives+ (gsvk-drawn) (gsvk-dispatches) (gsvk-bands) (gsvk-paged) (gsvk-copied) *left*)
    (format t "~D of them queued, in ~D batches; ended by a sampled page ~D, a page of another layout ~D~%" (gsvk-batched) (gsvk-batches)
            (gsvk-batch-why gsvk::+why-sample+) (gsvk-batch-why gsvk::+why-key+))
    (format t "words apart ~D, in all of local memory ~D~%" words rest)
    (let* ((wanted (append (mapcar #'insn-name (isa-insn-list 'isa.gs::gs-row)) (remove 'isa.gs::texel-before (mapcar #'insn-name (isa-insn-list 'isa.gs::gs-pixel)))
                           '((:way 0) (:way 1) (:way 2) (:way 3) (:copy))))
           (never (remove-if (lambda (r) (assoc r *had* :test #'equal)) wanted)))
      (format t "~D rules and ways, the rarest in ~D primitives; never there: ~A~%" (length wanted)
              (loop for r in wanted minimize (or (cdr (assoc r *had* :test #'equal)) 0)) (or never "none"))
      (when (or never (> (+ words rest *left*) 0)) (error "not all as wanted")))))
(present-close)
