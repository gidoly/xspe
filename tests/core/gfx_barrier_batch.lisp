;;;; tests/core/gfx_barrier_batch.lisp - unit tests for backend-neutral barrier batching helpers
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage #:xspe/tests/core-gfx-barrier-batch
  (:use #:cl))

(in-package #:xspe/tests/core-gfx-barrier-batch)

(defun assert-true (cond msg)
  (unless cond
    (error "FAIL: ~A" msg)))

(defun run-tests ()
  (assert-true (= core:+gfx-barrier-batch-max+ 32)
               "+gfx-barrier-batch-max+ should be 32")
  (assert-true (not (core:gfx-barrier-needed-p 0 0))
               "identical state 0->0 should not need a barrier")
  (assert-true (not (core:gfx-barrier-needed-p 4 4))
               "identical state 4->4 should not need a barrier")
  (assert-true (core:gfx-barrier-needed-p 0 4)
               "distinct state 0->4 should need a barrier")
  (assert-true (core:gfx-barrier-needed-p 4 8)
               "distinct state 4->8 should need a barrier")
  (assert-true (not (core:gfx-barrier-batch-flush-p 0 core:+gfx-barrier-batch-max+))
               "empty batch should not flush")
  (assert-true (not (core:gfx-barrier-batch-flush-p 31 core:+gfx-barrier-batch-max+))
               "batch with 31 entries should not flush for capacity")
  (assert-true (core:gfx-barrier-batch-flush-p 32 core:+gfx-barrier-batch-max+)
               "full batch (32) must flush")
  (assert-true (core:gfx-barrier-batch-flush-p 1 core:+gfx-barrier-batch-max+ t nil)
               "same-resource duplicate must flush to preserve ordering")
  (assert-true (core:gfx-barrier-batch-flush-p 1 core:+gfx-barrier-batch-max+ nil t)
               "stage-mask change must flush")
  (assert-true (= (core:gfx-barrier-merge-state 0 8) 8)
               "merge-state should yield destination state")
  (format t "OK: core gfx barrier batching tests passed (11/11).~%")
  t)

(run-tests)
