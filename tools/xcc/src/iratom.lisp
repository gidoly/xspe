;;;; iratom.lisp - the shared IR: the atomics of more than one instruction
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The registers are the value slots from d: P = R(d) the object's address, the others as each says.

(in-package :xcc)

(defun ir-atomic-rmw (k fetch-first w d)
  "K 0 add, 1 sub, 2 and, 3 or, 4 xor, 5 nand of the value in R(d + 1) into the object of width W at the
   address in R(d), in one step; R(d) is the value before (FETCH-FIRST 1) or after. R(d + 2) to R(d + 4) are
   free."
  (declare (type (unsigned-byte 32) k fetch-first d) (type (signed-byte 32) w))
  (let ((p (rr d)) (v (rr (+ d 1))) (x (rr (+ d 2))) (y (rr (+ d 3))) (z (rr (+ d 4))))
    (declare (type (unsigned-byte 32) p v x y z))
    (if (/= k 5)
        (progn
          (case k
            (1 (ir-const32 y 0)            ; sub: the add of the negation
               (ir-sub w y y v)
               (ir-fetch-add w x p y))
            (0 (ir-fetch-add w x p v))
            (2 (ir-fetch-and w x p v))
            (3 (ir-fetch-or w x p v))
            (t (ir-fetch-xor w x p v)))
          (if (= fetch-first 1)
              (ir-move (rr d) x)
              (case k (0 (ir-add w (rr d) x v)) (1 (ir-sub w (rr d) x v)) (2 (ir-and w (rr d) x v))
                (3 (ir-or w (rr d) x v)) (t (ir-xor w (rr d) x v)))))
        ;; nand: X the value seen, Y ~(X & V), until the cas finds X there
        (let ((again (ir-new-label)))
          (declare (type (unsigned-byte 32) again))
          (ir-load w x p 0)
          (ir-label again)
          (ir-and w y x v)
          (ir-const z +u64-max+)
          (ir-xor w y y z)
          (ir-move z x)
          (ir-cas w x p y)
          (ir-eq w z x z)
          (ir-br-z z again)
          (ir-move (rr d) (if (= fetch-first 1) x y)))))
  0)

(defun ir-compare-exchange (w d done)
  "if the object of width W at R(d) holds what is at the address in R(d + 1), R(d + 2) goes there; else what it
   holds goes to R(d + 1)'s address. R(d) is then 1 or 0. DONE: a new label. R(d + 3), R(d + 4) are free."
  (declare (type (signed-byte 32) w) (type (unsigned-byte 32) d done))
  (let ((p (rr d)) (v (rr (+ d 1))) (x (rr (+ d 2))) (y (rr (+ d 3))) (z (rr (+ d 4))))
    (declare (type (unsigned-byte 32) p v x y z))
    (ir-load w y v 0)
    (ir-move z y)
    (ir-cas w y p x)
    (ir-eq w (rr d) y z)
    (ir-br-nz (rr d) done)
    (ir-store w y v 0)
    (ir-label done))
  0)
