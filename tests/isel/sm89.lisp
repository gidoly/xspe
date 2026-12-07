;;;; sm89.lisp - SM89 -> SM89 identity pair covering and SM89-LANE-STEP verification.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(print-sm89-sm89 50)
(multiple-value-bind (passed total) (verify-sm89-scalar-tiles 20)
  (format t "sm89 scalar tiles encoded+executed: ~D/~D passed~%" passed total)
  (unless (= passed total)
    (error "isel_sm89 FAILED: ~D/~D scalar tiles passed" passed total)))
