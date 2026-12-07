;;;; provesm89.lisp - SAT proofs for SM89 -> SM89 identity pair and scalar tile alternatives.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(let ((rows (prove-sm89-sm89)))
  (prove-report "sm89 -> sm89" rows)
  (unless (= (count :proved rows :key #'caadr) (length rows))
    (error "isel_prove_sm89 FAILED: unproved identity coverings")))

(let ((alt-rows (prove-sm89-scalar-tiles)))
  (prove-report "sm89 scalar tile alternatives" alt-rows)
  (unless (= (count :proved alt-rows :key #'caadr) (length alt-rows))
    (error "isel_prove_sm89 FAILED: unproved scalar tile alternatives")))
