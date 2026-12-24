;;;; schedule.lisp - at which dots the actions (actions.lisp) happen: the words of each dot, in their order.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; [NESDEV] "PPU rendering", "PPU sprite evaluation".  A dot is of one of four kinds of line: a visible or the
;;;; pre-render line with the background or the sprites shown, or either one hidden.

(in-package :isa.ppu2c02)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +visible+ 0) (defconstant +pre-render+ 1) (defconstant +hidden+ 2)

  (defun action-word (name field)
    "the word of the action NAME with FIELD in its low bits"
    (let ((insn (find name (isa-insn-list 'dot) :key #'insn-name :test #'string=)))
      (unless insn (error "schedule: no action ~A" name))
      (logior (insn-match insn) field)))

  ;; a clause's field, of the dot's place in its range
  (defun one (place) (declare (ignore place)) 1)
  (defun first-p (place) (if (= place 0) 1 0))
  (defun slot-byte (place) (min (mod place 8) 3))
  (defun slot-number (place) (floor place 8))

  (defun schedule-words (clauses)
    "the words of each kind of line and dot, a list of actions (first one first), from CLAUSES"
    (let ((words (make-array (* 4 341) :initial-element nil)))
      (dolist (c clauses)
        (destructuring-bind (lines dots action &key phase field) c
          (dolist (line (case lines (:rendering (list +visible+ +pre-render+)) (:visible (list +visible+))
                              (:pre-render (list +pre-render+)) (:hidden (list +hidden+))))
            (dolist (range dots)
              (loop for dot from (first range) to (second range)
                    when (or (null phase) (member (mod (- dot (first range)) 8) phase))
                      do (push (action-word action (if field (funcall field (- dot (first range))) 0))
                               (aref words (+ (* 341 line) dot))))))))
      words)))

(defmacro define-schedule (name &rest clauses)
  "NAME: a word of up to 8 actions for each kind of line and dot, the first in the low byte.  A clause is (LINES
RANGES ACTION [:phase (p...)] [:field fn]): the action at the dots of RANGES whose place in the range mod 8 is in
:phase (all of them without it), its field (FN place)"
  (let* ((words (schedule-words clauses))
         (packed (loop for i below (length words)
                       for list = (reverse (aref words i))
                       when (> (length list) 8) do (error "schedule: ~D actions at kind ~D dot ~D"
                                                          (length list) (floor i 341) (mod i 341))
                       when list collect (list i (loop for w in list for s from 0 by 8 sum (ash w s))))))
    `(progn
       (declaim (type (simple-array u64 (1364)) ,name))
       (defparameter ,name (make-array 1364 :element-type 'u64 :initial-element 0))
       ,@(loop for (i w) in packed collect `(setf (aref ,name ,i) ,w)))))

;; the clauses are in the order of a dot: the background's, the pixel and the units, then the sprites'
(define-schedule *dot-words*
  (:visible ((0 0)) pattern-on-bus)
  (:rendering ((2 257) (322 337)) shift)
  (:rendering ((9 257) (329 337)) reload :phase (0))
  (:rendering ((1 256) (321 336)) name-byte :phase (0))
  (:rendering ((1 256) (321 336)) attribute-byte :phase (2))
  (:rendering ((1 256) (321 336)) pattern-low :phase (4))
  (:rendering ((1 256) (321 336)) pattern-high :phase (6))
  (:rendering ((1 256) (321 336)) coarse-x :phase (7))
  (:rendering ((256 256)) fine-y)
  (:rendering ((257 257)) copy-x)
  (:pre-render ((280 304)) copy-y)
  (:rendering ((337 337) (339 339)) name-byte)
  (:visible ((1 256)) pixel)
  (:visible ((1 256)) units-step :field one)
  (:rendering ((339 339)) units-count)
  (:rendering ((63 63) (255 255) (339 339)) oam2-go)
  (:visible ((1 64)) clear-buffer)
  (:visible ((2 64)) clear-write :phase (0 2 4 6))
  (:visible ((65 65)) eval-start)
  (:visible ((65 256)) eval-read :phase (0 2 4 6))
  (:visible ((66 256)) eval-write :phase (0 2 4 6) :field first-p)
  (:rendering ((257 320)) oam-rewind)
  (:rendering ((257 257)) fetch-start)
  ;; each slot's 8 dots read Y, the tile, the attributes and X four times, the address moving on after the first
  ;; three and the last; the PPU's reads: two nametable bytes it does not use, then the pattern's planes
  (:rendering ((257 320)) latch-sprite :field slot-byte)
  (:rendering ((257 320)) oam2-next :phase (0 1 2 7))
  (:rendering ((257 320)) name-unused :phase (0 2))
  (:rendering ((257 320)) sprite-low :phase (4))
  (:rendering ((257 320)) sprite-high :phase (6))
  (:rendering ((257 320)) load-unit :phase (7) :field slot-number)
  ;; then secondary OAM's byte at the address, index 0 when the fetches wrapped it
  (:rendering ((321 340)) oam2-buffer)
  (:hidden ((1 256)) backdrop)
  (:hidden ((1 256)) units-step))

(declaim (type chip *chip*))

(defun run-dot (kind line dot)
  "the actions of DOT of LINE, a line of KIND (+VISIBLE+, +PRE-RENDER+, +HIDDEN+; 3 has none)"
  (declare (type u8 kind) (type u16 line dot))
  (setq *at-line* line *at-dot* dot)
  (let ((w (aref *dot-words* (+ (* 341 kind) dot))))
    (declare (type u64 w))
    (loop while (/= w 0)
          do (run-action *chip* (logand w 255))
             (setq w (ash w -8))))
  nil)
