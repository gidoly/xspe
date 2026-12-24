;;;; irflow.lisp - the shared IR: a many-way branch on an integer
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; C's switch, a Rust match on integers or on a tag, ALGOL's case: the front end gives each value its label.

(in-package :xcc)

;; A switch's cases, gathered before any code (ir-switch-begin, an ir-switch-add each, then ir-switch-dispatch),
;; sorted and joined into ranges, then a balanced tree of compares. A switch inside the body gathers only after
;; its outer one's code is out, so one table serves all of them. A key is
;; the case's value converted to the controlling type, with the sign bit flipped where the type is signed: keys
;; order as unsigned numbers whatever the type. LAB is the label of the first case of a chain (case 1: case 2:),
;; so the cases that reach one place share it.
(defconstant +cases-cap+ (cap "cases" 65536) "the cases of one switch")
(defconstant +case-leaf+ 3 "ranges a leaf of the tree tests one after another")

(defstore sw *sw*
  (n) (bias nil (unsigned-byte 64)) (sg nil (unsigned-byte 8)) (bits) (cw nil (unsigned-byte 8)) (def)
  (lo +cases-cap+ (unsigned-byte 64)) (hi +cases-cap+ (unsigned-byte 64)) (lab +cases-cap+))
(defaccess sw *sw*)

(defun case-key (v)
  "the key of the case value V, converted to the controlling type"
  (declare (type (signed-byte 64) v))
  (let* ((bits (sw bits)) (u (u64 v)))
    (declare (type (unsigned-byte 32) bits) (type (unsigned-byte 64) u))
    (when (< bits 64)
      (setq u (ldb (byte bits 0) u))
      (when (and (= (sw sg) 1) (logbitp (- bits 1) u))
        (setq u (logior u (logxor #xFFFFFFFFFFFFFFFF (ldb (byte bits 0) #xFFFFFFFFFFFFFFFF))))))
    (logxor u (sw bias))))

(defun case-sort ()
  "the table by key (a shell sort), then a run of neighbouring keys with one label as one range"
  (let ((n (sw n)) (gap 1) (m 0))
    (declare (type (unsigned-byte 32) n gap m))
    (loop while (< (* gap 3) n) do (setq gap (+ (* gap 3) 1)))
    (loop while (> gap 0)
          do (loop for i from gap below n
                   do (let ((key (sw lo i)) (lab (sw lab i)) (j i))
                        (declare (type (unsigned-byte 64) key) (type (unsigned-byte 32) lab j))
                        (loop while (and (>= j gap) (> (sw lo (- j gap)) key))
                              do (setf (sw lo j) (sw lo (- j gap)) (sw lab j) (sw lab (- j gap)))
                                 (setq j (- j gap)))
                        (setf (sw lo j) key (sw lab j) lab)))
             (setq gap (floor gap 3)))
    (dotimes (i n)
      (let ((key (sw lo i)) (lab (sw lab i)))
        (declare (type (unsigned-byte 64) key) (type (unsigned-byte 32) lab))
        (when (and (> m 0) (= (sw hi (- m 1)) key))
          (if (= (sw sg) 1)
              (lrefuse "two cases of one switch with the value " (:dec (s64 (logxor key (sw bias)))))
              (lrefuse "two cases of one switch with the value " (:udec key))))
        (if (and (> m 0) (= (sw lab (- m 1)) lab) (= (- key 1) (sw hi (- m 1))))
            (setf (sw hi (- m 1)) key)
            (progn (setf (sw lo m) key (sw hi m) key (sw lab m) lab)
                   (setq m (+ m 1))))))
    (setf (sw n) m))
  0)

(defun case-konst (r key)
  "the value of KEY to R: at a compare of 32 bits or fewer its low 32, else all 64"
  (declare (type (unsigned-byte 32) r) (type (unsigned-byte 64) key))
  (let ((v (logxor key (sw bias))))
    (declare (type (unsigned-byte 64) v))
    (ir-const r (if (< (sw cw) 3) (sext32 v) v)))
  0)

(defun case-tree (i j kmin kmax d)
  "branches for the ranges I below J, the controlling value in R(d) known to have a key from KMIN to KMAX"
  (declare (type (unsigned-byte 32) i j d) (type (unsigned-byte 64) kmin kmax))
  (let ((x (rr d)) (tc (rr (+ d 1))) (tv (rr (+ d 2))) (cw (sw cw)) (sg (sw sg)))
    (declare (type (unsigned-byte 32) x tc tv) (type (unsigned-byte 8) cw sg))
    (when (> (- j i) +case-leaf+)
      (let ((mid (floor (+ i j) 2)) (left (ir-new-label)))
        (declare (type (unsigned-byte 32) mid left))
        (case-konst tc (sw lo mid))
        (ir-lt (= sg 1) cw tc x tc)
        (ir-br-nz tc left)
        (case-tree mid j (sw lo mid) kmax d)
        (ir-label left)
        (case-tree i mid kmin (- (sw lo mid) 1) d)
        (return-from case-tree 0)))
    (loop for c from i below j
          do (let ((lo (sw lo c)) (hi (sw hi c)) (lab (sw lab c)))
               (declare (type (unsigned-byte 64) lo hi) (type (unsigned-byte 32) lab))
               (cond
                 ;; every key left is this range's
                 ((and (<= lo kmin) (>= hi kmax))
                  (ir-br lab)
                  (return-from case-tree 0))
                 ((= lo hi)
                  (case-konst tc lo)
                  (ir-eq cw tc x tc)
                  (ir-br-nz tc lab))
                 ;; a range at an end of the keys left, or from 0: one compare; else x - lo <= hi - lo, unsigned
                 ((<= lo kmin)
                  (case-konst tc hi)
                  (ir-le (= sg 1) cw tc x tc)
                  (ir-br-nz tc lab))
                 ((>= hi kmax)
                  (case-konst tc lo)
                  (ir-le (= sg 1) cw tc tc x)
                  (ir-br-nz tc lab))
                 (t
                  (let ((from x))
                    (declare (type (unsigned-byte 32) from))
                    (when (/= lo (sw bias))       ; the value 0
                      (case-konst tv lo)
                      (ir-sub cw tv x tv)
                      (setq from tv))
                    ;; HI - LO as an unsigned number of the compare's width
                    (ir-const tc (if (< cw 3) (sext32 (- hi lo)) (- hi lo)))
                    (ir-le nil cw tc from tc)
                    (ir-br-nz tc lab))))
               (when (= lo kmin) (setq kmin (ldb (byte 64 0) (+ hi 1))))))
    (ir-br (sw def)))
  0)

(defun ir-switch-begin (sg cw bits)
  "a switch on a value of BITS bits, signed if SG, compared at width code CW (2 or 3)"
  (declare (type (unsigned-byte 8) sg) (type (unsigned-byte 32) cw bits))
  (setf (sw n) 0 (sw sg) sg (sw cw) cw (sw bits) bits (sw bias) (if (= sg 1) #x8000000000000000 0))
  0)

(defun ir-switch-add (v lab)
  "the value V goes to the label LAB"
  (declare (type (signed-byte 64) v) (type (unsigned-byte 32) lab))
  (let ((at (sw n)))
    (declare (type (unsigned-byte 32) at))
    (if (>= at +cases-cap+)
        (lrefuse "a switch of " (:udec (+ at 1)) " cases, past the " (:udec +cases-cap+) " of one switch")
        (let ((key (case-key v)))
          (declare (type (unsigned-byte 64) key))
          (setf (sw lo at) key (sw hi at) key (sw lab at) lab (sw n) (+ at 1)))))
  0)

(defun ir-switch-dispatch (d other)
  "the branches: the value in R(d) to its case's label, else to OTHER; R(d + 1) and R(d + 2) are free"
  (declare (type (unsigned-byte 32) d other))
  (case-sort)
  (unless (lw-ok) (return-from ir-switch-dispatch 0))
  (setf (sw def) other)
  (let* ((bits (sw bits)) (sg (sw sg)) (mask (ldb (byte bits 0) #xFFFFFFFFFFFFFFFF)) (smax 0))
    (declare (type (unsigned-byte 32) bits) (type (unsigned-byte 8) sg) (type (unsigned-byte 64) mask smax))
    (setq smax (ash mask -1))
    (case-tree 0 (sw n)
               (if (= sg 1) (logxor #xFFFFFFFFFFFFFFFF smax (sw bias)) 0)
               (if (= sg 1) (logxor smax (sw bias)) mask)
               d))
  0)
