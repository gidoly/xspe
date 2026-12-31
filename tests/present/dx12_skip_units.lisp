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
               '(1 0 1 1 1))))
    ;; 5. DX12 pr-kept-* PSO continuation + invalidation + units-gen / cbuf-bound-gen soundness
    (let ((g (make-test-draw-gfx 0 0 0)))
      (present-pso-dirty-hint-set 1)
      (let ((pso1 (present-pipeline g))
            (h0 (pr-kept-hits p)))
        (declare (type u64 pso1 h0))
        (check "initial present-pipeline populates pr-kept-valid"
               (list (/= pso1 0) (pr-kept-valid p) (= (pr-kept-pso p) pso1))
               '(t 1 t))
        (present-pso-dirty-hint-set 0)
        (let ((pso2 (present-pipeline g)))
          (declare (type u64 pso2))
          (check "clean pso-dirty-hint hits pr-kept-* continuation"
                 (list (= pso2 pso1) (> (pr-kept-hits p) h0))
                 '(t t)))
        ;; Flush invalidates pr-kept-valid, bumps units-gen and cbuf-bound-gen
        (let ((ug0 (present-dx12-units-gen))
              (bg0 (present-dx12-cbuf-bound-gen)))
          (present-flush p)
          (check "present-flush invalidates pr-kept-valid and bumps units-gen + cbuf-bound-gen"
                 (list (pr-kept-valid p) (> (present-dx12-units-gen) ug0) (> (present-dx12-cbuf-bound-gen) bg0))
                 '(0 t t)))
        (present-frame p)
        (present-pso-dirty-hint-reset))
      ;; present-units-reset, present-srvs-drop, and present-dx12-snap-invalidate bump units-gen
      (let ((ug1 (present-dx12-units-gen)))
        (present-units-reset)
        (check "present-units-reset bumps units-gen" (> (present-dx12-units-gen) ug1) t))
      (let ((ug2 (present-dx12-units-gen)))
        (present-srvs-drop 1)
        (check "present-srvs-drop bumps units-gen" (> (present-dx12-units-gen) ug2) t))
      (let ((ug3 (present-dx12-units-gen)))
        (present-dx12-snap-invalidate 1)
        (check "present-dx12-snap-invalidate bumps units-gen" (> (present-dx12-units-gen) ug3) t))
      ;; present-bind-units elides redundant host-dx12p-bind-textures on same cmd when unchanged
      (present-unit-bind 0 513 1)
      (present-dx12-trace-reset t)
      (present-bind-units)
      (let ((n1 (count-if (lambda (e) (and (consp e) (equal (car e) "bind-textures"))) *present-dx12-trace*)))
        (present-bind-units)
        (let ((n2 (count-if (lambda (e) (and (consp e) (equal (car e) "bind-textures"))) *present-dx12-trace*)))
          (check "present-bind-units skips redundant bind-textures on unchanged units"
                 (list n1 n2) '(1 1))))
      ;; 6. PR #6166 review checks: patch-points in rt-fmt-key, cbuf-invalidate-range -> bound-gen, present-reset -> kept-valid=0
      (let ((g1 (make-test-draw-gfx 0 0 0))
            (g2 (make-test-draw-gfx 0 0 0)))
        (setf (gfx-ref g1 primitive patch-points) 3
              (gfx-ref g2 primitive patch-points) 4)
        (check "dx12-pass-rt-fmt-key distinguishes patch-points"
               (/= (dx12-pass-rt-fmt-key g1) (dx12-pass-rt-fmt-key g2)) t))
      (let ((cc *present-cbufcache*)
            (bg0 (present-dx12-cbuf-bound-gen)))
        (setf (aref (pcb-valid cc) 0) 1
              (aref (pcb-address cc) 0) #x40000
              (aref (pcb-bytes cc) 0) 256
              (pcb-active cc) 1
              (pcb-min-addr cc) #x40000
              (pcb-max-addr cc) #x40100
              (pcb-pbm-all cc) 1)
        (present-cbuf-invalidate-range #x40000 64)
        (check "present-cbuf-invalidate-range bumps cbuf-bound-gen"
               (> (present-dx12-cbuf-bound-gen) bg0) t)
        ;; present-cbuf-signal dropping an intra-job entry also bumps cbuf-bound-gen
        (let ((bg1 (present-dx12-cbuf-bound-gen)))
          (setf (aref (pcb-valid cc) 0) 1
                (aref (pcb-wseen cc) 0) 0
                (pcb-active cc) 1)
          (present-cbuf-signal)
          (check "present-cbuf-signal bumps cbuf-bound-gen on drop"
                 (> (present-dx12-cbuf-bound-gen) bg1) t)))
      ;; present-units-unbind bumps units-gen when unit-mask /= 0 and is a no-op when 0
      (present-unit-bind 0 513 1)
      (let ((ug4 (present-dx12-units-gen)))
        (present-units-unbind)
        (let ((ug5 (present-dx12-units-gen)))
          (present-units-unbind)
          (check "present-units-unbind bumps units-gen iff unit-mask /= 0"
                 (list (> ug5 ug4) (= (present-dx12-units-gen) ug5)) '(t t))))
      (setf (pr-kept-valid p) 1 (pr-kept-pso p) #x1234)
      (let ((p2 (make-present)))
        (setf (pr-kept-valid p2) 1 (pr-kept-pso p2) #x1234 (pr-bound-root-sig p2) #x5678)
        (present-reset p2)
        (check "present-reset clears pr-kept-valid, pr-kept-pso, and pr-bound-root-sig"
               (list (pr-kept-valid p2) (pr-kept-pso p2) (pr-bound-root-sig p2)) '(0 0 0)))
      ;; 7. PSO-only switch with same root sig preserves CBV & texture-unit caches; root-sig/dyn-state/flush resets them
      (let ((ga (make-test-draw-gfx 0 0 0))
            (gb (make-test-draw-gfx 0 0 0)))
        (setf (gfx-ref ga depth test) 0
              (gfx-ref gb depth test) 1)
        (present-frame p)
        (let ((pso-a (present-pipeline ga)))
          (declare (type u64 pso-a))
          (present-unit-bind 0 513 1)
          (present-bind-units)
          (let ((bg-a (present-dx12-cbuf-bound-gen))
                (rs-a (pr-bound-root-sig p)))
            (present-dx12-trace-reset t)
            (let ((pso-b (present-pipeline gb)))
              (declare (type u64 pso-b))
              (present-bind-units)
              (let ((bind-tex-n (count-if (lambda (e) (and (consp e) (equal (car e) "bind-textures")))
                                          *present-dx12-trace*)))
                (check "PSO switch with same root sig preserves CBV & texture-unit caches"
                       (list (/= pso-a 0) (/= pso-b 0) (/= pso-a pso-b)
                             (= (pr-bound-root-sig p) rs-a)
                             (= (present-dx12-cbuf-bound-gen) bg-a)
                             (= bind-tex-n 0))
                       '(t t t t t t))))
            ;; Changing root sig invalidates CBV & texture-unit caches and updates pr-bound-root-sig
            (let ((saved-rs (pr-root-sig p))
                  (bg-b (present-dx12-cbuf-bound-gen)))
              (setf (pr-root-sig p) (wrap 64 (+ saved-rs 16)))
              (present-dx12-trace-reset t)
              (present-pipeline ga)
              (present-bind-units)
              (let ((bind-tex-n (count-if (lambda (e) (and (consp e) (equal (car e) "bind-textures")))
                                          *present-dx12-trace*)))
                (check "root-sig change invalidates CBV & texture-unit caches"
                       (list (= (pr-bound-root-sig p) (pr-root-sig p))
                             (> (present-dx12-cbuf-bound-gen) bg-b)
                             (= bind-tex-n 1))
                       '(t t t)))
              (setf (pr-root-sig p) saved-rs))
            ;; present-invalidate-dyn-state (clear/blit/etc.) resets pr-bound-root-sig
            (present-invalidate-dyn-state p)
            (check "present-invalidate-dyn-state resets pr-bound-root-sig"
                   (pr-bound-root-sig p) 0)
            ;; present-flush resets pr-bound-root-sig; present-frame restores it
            (present-pipeline ga)
            (present-flush p)
            (let ((rs-after-flush (pr-bound-root-sig p)))
              (present-frame p)
              (check "present-flush resets pr-bound-root-sig and present-frame restores it"
                     (list rs-after-flush (= (pr-bound-root-sig p) (pr-root-sig p)))
                     '(0 t))))))))
  (present-close))

(run-dx12-skip-units-test)
