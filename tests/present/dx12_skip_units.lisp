;;;; dx12_skip_units.lisp - verify present-draw skips texture-unit uploads on target/pipeline refusal and re-binds after flush.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *test-units-calls* 0)
(defparameter *test-units-rc* 0)
(defparameter *test-units-flush* nil)
(defparameter *test-bind-calls* 0)

(defun present-draw-units (p g)
  (declare (type present p) (type gfx g) (ignore g))
  (setq *test-units-calls* (+ *test-units-calls* 1))
  (when *test-units-flush*
    (setq *test-units-flush* nil)
    (present-flush p)
    (present-frame p))
  *test-units-rc*)

(defun present-draw-bind (p g)
  (declare (type present p) (type gfx g) (ignore p g))
  (setq *test-bind-calls* (+ *test-bind-calls* 1))
  1)

(defun make-test-draw-gfx (nrt fmt addr)
  (let ((g (make-gfx)))
    (setf (gfx-ref g pass width) 64
          (gfx-ref g pass height) 64
          (gfx-color-target-count g) nrt
          (gfx-ref g color-target 0 format) fmt
          (gfx-ref g attachment 0 address) addr
          (gfx-ref g blend 0 write-enable) 1
          (gfx-ref g blend 0 write-mask) #xF
          (gfx-viewport-count g) 1
          (gfx-ref g viewport 0 width) 64.0
          (gfx-ref g viewport 0 height) 64.0
          (gfx-ref g viewport 0 max-depth) 1.0
          (gfx-scissor-count g) 1
          (gfx-ref g scissor 0 width) 64
          (gfx-ref g scissor 0 height) 64
          (gfx-primitive-topology g) (gfx-code topology triangle-list)
          (gfx-raster-cull-mode g) (gfx-code cull-mode none)
          (gfx-raster-depth-clip g) 1
          (gfx-ref g draw kind) (gfx-code draw-kind direct)
          (gfx-ref g draw count) 3
          (gfx-ref g draw instances) 1)
    g))

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S want ~S" label got want)))

(defun run-dx12-skip-units-test ()
  (present-dx12-trace-reset t)
  (present-open 64 64 2)
  (let ((p *present*))
    (present-frame p)
    ;; 1. Refused target format -> present-pass-targets returns 2, present-draw-units NOT called
    (setq *test-units-calls* 0 *test-bind-calls* 0 *test-units-rc* 0)
    (let ((g (make-test-draw-gfx 1 #xFFFFFF #x10000)))
      (multiple-value-bind (why img) (present-draw p g 0 0)
        (check "skip on target refusal does not call present-draw-units"
               (list why img *test-units-calls* *test-bind-calls*)
               '(2 0 0 0))))
    ;; 2. Refused pipeline (unregistered VS handle -> vs-sz=0) -> returns 3, present-draw-units NOT called
    (setq *test-units-calls* 0 *test-bind-calls* 0 *test-units-rc* 0)
    (let ((g (make-test-draw-gfx 0 0 0)))
      (multiple-value-bind (why img) (present-draw p g #xDEAD0001 0)
        (check "skip on pipeline refusal does not call present-draw-units"
               (list why img *test-units-calls* *test-bind-calls*)
               '(3 0 0 0))))
    ;; 3. Valid target + pipeline, unit refusal -> present-draw-units called once, present-draw-bind skipped
    (setq *test-units-calls* 0 *test-bind-calls* 0 *test-units-rc* 7)
    (let ((g (make-test-draw-gfx 0 0 0)))
      (multiple-value-bind (why img) (present-draw p g 0 0)
        (check "unit refusal returns reason and skips draw-bind"
               (list why img *test-units-calls* *test-bind-calls*)
               '(7 0 1 0))))
    ;; 4. Valid draw where present-draw-units flushes the frame -> re-binds pipeline and completes draw
    (setq *test-units-calls* 0 *test-bind-calls* 0 *test-units-rc* 0 *test-units-flush* t)
    (let ((g (make-test-draw-gfx 0 0 0))
          (d0 (pr-draws p)))
      (multiple-value-bind (why img) (present-draw p g 0 0)
        (check "mid-unit flush re-binds pipeline and completes draw"
               (list why img *test-units-calls* *test-bind-calls* (- (pr-draws p) d0))
               '(1 0 1 1 1)))))
  (present-close))

(run-dx12-skip-units-test)
