;;;; compose.lisp - the DS's E2D-COMPOSE and E2D-DRAW-OBJECTS: each engine's line and its objects by the rules of a pixel
;;;; (src/isa/nds2d/lines.lisp, objlines.lisp) over copies of its memories, which the writers' marks (vram.lisp) keep up.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;;
;;;; A copy keeps, beside each unit, the store's address that the unit came from: a line copies the units whose address is
;;;; another one now, or which a writer marked, by words, and nothing else.

(in-package :sys.nds)

;; a copy for engine A and one for B, and the same two over bands.lisp's copy of the memories, of the backgrounds'
;; memories and of the objects': none is part of a save state, each is filled again from what it copies
(declaim (type (simple-array (unsigned-byte 64) (4)) *compose-marks* *compose-object-marks*))
(defvar *compose-marks* (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *compose-object-marks* (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0))
(defvar *compose-a* (isa.nds2d:make-p2))
(defvar *compose-b* (isa.nds2d:make-p2))
(defvar *compose-bands-a* (isa.nds2d:make-p2))
(defvar *compose-bands-b* (isa.nds2d:make-p2))
(defvar *objects-a* (isa.nds2d:make-p2o))
(defvar *objects-b* (isa.nds2d:make-p2o))
(defvar *objects-bands-a* (isa.nds2d:make-p2o))
(defvar *objects-bands-b* (isa.nds2d:make-p2o))
;; the store's address that each unit of copy K came from, 0 for no bank: from 53*K the backgrounds' 32 units of 16 KiB,
;; the 4 slots of 8 KiB of their extended palettes, the objects' 16 units and their extended palette's one
(declaim (type (simple-array (unsigned-byte 32) (212)) *compose-from*))
(defvar *compose-from* (make-array 212 :element-type '(unsigned-byte 32) :initial-element 0))
(define-run-variables *compose-marks* *compose-object-marks* *compose-from* *compose-a* *compose-b* *compose-bands-a*
                      *compose-bands-b* *objects-a* *objects-b* *objects-bands-a* *objects-bands-b*)

(defun compose-take (bands)
  "the writers' marks since the last line of the live memories (BANDS 0) or of bands.lisp's copy, for both engines'
   backgrounds and objects"
  (declare (type u8 bands))
  (let ((new (if (= bands 1) *compose-copied* *compose-changed*)))
    (declare (type u64 new))
    (when (/= new 0)
      (dotimes (n 2)
        (let ((j (+ (* 2 bands) n)))
          (declare (type (integer 0 3) j))
          (setf (aref *compose-marks* j) (logior (aref *compose-marks* j) new)
                (aref *compose-object-marks* j) (logior (aref *compose-object-marks* j) new))))
      (if (= bands 1) (setq *compose-copied* 0) (setq *compose-changed* 0))))
  nil)

;; COUNT halfwords (a multiple of 4) into ARRAY from AT, from the store at A, zeros where A is 0
(defmacro compose-copy (array at a count)
  `(if (= ,a 0)
       (dotimes (i ,count) (setf (aref ,array (+ ,at i)) 0))
       (dotimes (i (ash ,count -2))
         (let ((w (mem-read 64 (+ ,a (* 8 i)) :le)) (to (+ ,at (* 4 i))))
           (declare (type u64 w) (type u32 to))
           (setf (aref ,array to) (ldb (byte 16 0) w) (aref ,array (+ to 1)) (ldb (byte 16 16) w)
                 (aref ,array (+ to 2)) (ldb (byte 16 32) w) (aref ,array (+ to 3)) (ldb (byte 16 48) w))))))

;; the unit of SPACE at OFFSET into ARRAY, when it lies elsewhere than what SLOT holds came from, or was written
(defmacro compose-unit (slot space offset marks array at count)
  `(let ((a (vram-addr ,space ,offset))
         (store (if (= *compose-bands* 1) +bands-store+ +vram-store+))
         (s ,slot))
     (declare (type u32 a store s))
     (when (or (/= a (aref *compose-from* s)) (and (/= a 0) (logbitp (ash (- a store) -14) ,marks)))
       (compose-copy ,array ,at a ,count)
       (setf (aref *compose-from* s) a))))

(defun compose-backgrounds (p k id marks)
  "engine ID's backgrounds' memories into P, copy K, after the writes that MARKS names"
  (declare (type isa.nds2d:p2 p) (type u32 k id) (type u64 marks))
  (let ((base (* 53 k)) (bg (if (= id 0) +vram-bga+ +vram-bgb+)) (ext (if (= id 0) +vram-bgexta+ +vram-bgextb+))
        (vram (isa.nds2d:p2-vram p)) (extended (isa.nds2d:p2-extended p)) (palette (isa.nds2d:p2-palette p)))
    (declare (type u32 base) (type u8 bg ext))
    (dotimes (u (if (= id 0) 32 8))
      (compose-unit (+ base u) bg (* u 16384) marks vram (* u 8192) 8192))
    (dotimes (u 4)
      (compose-unit (+ base 32 u) ext (* u 8192) marks extended (* u 4096) 4096))
    (when (or (logbitp +changed-pal+ marks) (logbitp +changed-map+ marks)) (compose-copy palette 0 +pal-base+ 1024)))
  nil)

(defun compose-objects (p k id marks)
  "engine ID's objects' memories into P, copy K, after the writes that MARKS names"
  (declare (type isa.nds2d:p2o p) (type u32 k id) (type u64 marks))
  (let ((base (+ (* 53 k) 36)) (obj (if (= id 0) +vram-obja+ +vram-objb+)) (ext (if (= id 0) +vram-objexta+ +vram-objextb+))
        (vram (isa.nds2d:p2o-ovram p)) (palette (isa.nds2d:p2o-opal p)) (extended (isa.nds2d:p2o-oext p)))
    (declare (type u32 base) (type u8 obj ext))
    (dotimes (u (if (= id 0) 16 8))
      (compose-unit (+ base u) obj (* u 16384) marks vram (* u 8192) 8192))
    (compose-unit (+ base 16) ext 0 marks extended 0 4096)
    (when (or (logbitp +changed-pal+ marks) (logbitp +changed-map+ marks)) (compose-copy palette 0 (+ +pal-base+ (* id #x400) #x200) 256)))
  nil)

(defun isa.nds2d:e2d-compose (e line)
  "line LINE of engine E composed into E2D-SHOWN"
  (declare (type isa.nds2d:e2d e) (type u32 line))
  (let* ((id (isa.nds2d:e2d-id e)) (k (+ id (* 2 *compose-bands*))))
    (declare (type u32 id k))
    (compose-take *compose-bands*)
    (let ((p (case k (0 *compose-a*) (1 *compose-b*) (2 *compose-bands-a*) (t *compose-bands-b*)))
          (marks (aref *compose-marks* k)))
      (declare (type u64 marks))
      (when (/= marks 0)
        (compose-backgrounds p k id marks)
        (setf (aref *compose-marks* k) 0))
      (isa.nds2d:p2-compose p e line)))
  nil)

(defun isa.nds2d:e2d-draw-objects (e line)
  "the objects' line LINE of engine E into its o-col, o-prio, o-kind, o-alpha, o-win"
  (declare (type isa.nds2d:e2d e) (type u32 line))
  (let* ((id (isa.nds2d:e2d-id e)) (k (+ id (* 2 *compose-bands*))))
    (declare (type u32 id k))
    (compose-take *compose-bands*)
    (let ((p (case k (0 *objects-a*) (1 *objects-b*) (2 *objects-bands-a*) (t *objects-bands-b*)))
          (marks (aref *compose-object-marks* k)))
      (declare (type u64 marks))
      (when (/= marks 0)
        (compose-objects p k id marks)
        (setf (aref *compose-object-marks* k) 0))
      (isa.nds2d:p2o-line p e line)))
  nil)
