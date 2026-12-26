;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; copy_buffer_gfx.lisp - unit test for core:gfx copy-buffer event op.
(in-package :core)

(let ((g (make-gfx)))
  (let ((s0 (gfx-ref g copy-buffer serial)))
    (gfx-copy-buffer g #x20000 #x40 #x10000 #x80 #x1000)
    (assert (= (gfx-ref g copy-buffer dst) #x20000))
    (assert (= (gfx-ref g copy-buffer dst-offset) #x40))
    (assert (= (gfx-ref g copy-buffer src) #x10000))
    (assert (= (gfx-ref g copy-buffer src-offset) #x80))
    (assert (= (gfx-ref g copy-buffer bytes) #x1000))
    (assert (= (gfx-ref g copy-buffer serial) (wrap 32 (+ s0 1)))))
  (format t "PASS present_copy_buffer_gfx~%"))
