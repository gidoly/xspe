;;;; edit.lisp - how a setting of xmb changes while it is edited (Left, Right, the pages, the wheel)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

;;; A setting of xmb changes only between Enter and Enter (README.md, "The input"). While it changes, each
;;; step D (-1 Left, +1 Right, -8 and +8 the pages, the wheel's notches) gives its next value. There are
;;; three kinds of value:
;;;
;;;   +ED-CLAMP+   a number from LO to HI, stepped by D and stopped at the ends (Jobs at once, the Memory's
;;;                place in its list of sizes)
;;;   +ED-ROUND+   one of HI + 1 names (LO is 0), one place a step whatever D's size, round at the ends
;;;                (the colours, the background)
;;;   +ED-TOGGLE+  on (1) or off (0): an odd step turns it, an even one (a page) does not (a flag, a card,
;;;                a category shown or hidden)

(in-package :gui.ui)

(defconstant +ed-clamp+ 0)
(defconstant +ed-round+ 1)
(defconstant +ed-toggle+ 2)

(defun ed-clamp (val d lo hi)
  (declare (type (signed-byte 32) val d lo hi))
  (let ((v (+ val d)))
    (declare (type (signed-byte 32) v))
    (cond ((< v lo) lo) ((> v hi) hi) (t v))))

(defun ed-round (val d hi)
  (declare (type (signed-byte 32) val d hi))
  (let ((n (+ hi 1)) (s (if (> d 0) 1 -1)))
    (declare (type (signed-byte 32) n s))
    (if (<= n 0) 0 (the (signed-byte 32) (mod (+ val s) n)))))

(defun ed-toggle (val d)
  (declare (type (signed-byte 32) val d))
  (if (oddp d) (if (= val 0) 1 0) val))

(define-entry ed-next "ed_next" (kind val d lo hi)
  "the value after the step D of a setting of the kind KIND (+ED-CLAMP+, +ED-ROUND+, +ED-TOGGLE+) whose value
   is VAL, from LO to HI"
  (declare (type (signed-byte 32) kind val d lo hi))
  (the (signed-byte 32)
       (cond ((= kind +ed-clamp+) (ed-clamp val d lo hi))
             ((= kind +ed-round+) (ed-round val d hi))
             (t (ed-toggle val d)))))

(define-entry ed-can-step "ed_can_step" (kind val d lo hi)
  "1 when stepping VAL by D (-1 or +1) can move (including wrapping round), 0 when a clamped value is at that end"
  (declare (type (signed-byte 32) kind val d lo hi))
  (the (signed-byte 32)
       (cond
         ((= kind +ed-clamp+)
           (cond
             ((< d 0) (if (> val lo) 1 0))
             ((< val hi) 1)
             (t 0)))
         ((> hi lo) 1)
         (t 0))))
