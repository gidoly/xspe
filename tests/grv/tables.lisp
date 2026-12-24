;;;; tables.lisp - a picture whose dots read the chip's tables at places of their own ((:chip ... :dot), src/core/layers.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Loaded after picstates.lisp. TABLE-PICTURE draws it with its tables and registers written in the middle of the lines,
;;;; against what its text says of each dot (layers.lisp's run); TABLING-STATES are for the graph's judge (tables-graph.lisp).

(defpackage :test.tables (:use :cl :core :lib) (:export #:table-picture))
(in-package :test.tables)

;; 32 bytes of 8 bits, four to a word of a span, and under them 12 entries of 4 bits, eight to a word
(deflayers tabling "a dot reads tables of the chip's at places of its own"
  (:size 40 16) (:beam 6 (entry 31) (few 7)) (:memory ram 512 8) (:chip r 4 8) (:chip pal 32 8 :dot) (:chip small 12 4 :dot) (:colours 256)
  (:backdrop (logand (r 2) 7))
  (:layer map (:when (logbitp 0 (r 0))) (:shows (> entry 0)) (:colour (pal entry)) (:rank 1))
  (:layer over (:shows (>= x 30)) (:colour (logior (ash (small few) 4) (logand (pal 31) 15))) (:rank 0)))

(defvar *ram* (make-array 512 :element-type 'u8 :initial-element 0))
(defvar *chip* (make-array 4 :element-type 'u8 :initial-element 0))
(defvar *pal* (make-array 32 :element-type 'u8 :initial-element 0))
(defvar *small* (make-array 12 :element-type 'u8 :initial-element 0))
(defvar *want* (make-array 640 :element-type 'u32 :initial-element 0))

(define-layer-rows tabling tabling (ram i (aref *ram* i) :page 64) (r i (aref *chip* i)) (pal i (aref *pal* i)) (small i (aref *small* i))
  (colours i (* i #x010101)))

(defun table-state ()
  "random registers and tables"
  (dotimes (i 4) (setf (aref *chip* i) (logand (random-bits) 255)))
  (setf (aref *chip* 0) (logior (aref *chip* 0) (if (= (random-below 8) 0) 0 1)))
  (dotimes (i 32) (setf (aref *pal* i) (logand (random-bits) 255)))
  (dotimes (i 12) (setf (aref *small* i) (logand (random-bits) 15)))
  (tabling-changed))

(defun table-line (y)
  "line Y, a table or a register written before some dots -> *WANT*, what the picture's text says of each"
  (declare (type u32 y))
  (let ((writes 0))
    (declare (type u32 writes))
    (dotimes (x 40)
      (when (and (< writes 5) (> x 0) (= (random-below 6) 0))
        (case (random-below 4)
          ((0 1) (setf (aref *pal* (random-below 32)) (logand (random-bits) 255)))
          (2 (setf (aref *small* (random-below 12)) (logand (random-bits) 15)))
          (t (setf (aref *chip* (random-of 0 2)) (logand (random-bits) 255))))
        (setq writes (+ writes 1))
        (tabling-changed))
      (let ((entry (random-below 32)) (few (random-below 8)))
        (declare (type u32 entry few))
        (tabling-dot x y entry few)
        (setf (aref *want* (+ (* 40 y) x))
              (* #x010101 (cond ((>= x 30) (logior (ash (aref *small* few) 4) (logand (aref *pal* 31) 15)))
                                ((and (> entry 0) (logbitp 0 (aref *chip* 0))) (aref *pal* entry))
                                (t (logand (aref *chip* 2) 7))))))))
  (tabling-line y)
  nil)

(defun table-picture ()
  "a random picture -> how many of its dots differ from the text"
  (let ((bad 0))
    (declare (type u32 bad))
    (table-state)
    (dotimes (y 16) (table-line y))
    (dotimes (y 16) (dotimes (x 40) (unless (= (tabling-pixel x y) (aref *want* (+ (* 40 y) x))) (setq bad (+ bad 1)))))
    bad))

(define-picture-states tabling-states
  :size (40 16) :states 8
  :state ((k) (table-state))
  :line ((y) (table-line y))
  :pixel ((x y) (tabling-pixel x y)))
