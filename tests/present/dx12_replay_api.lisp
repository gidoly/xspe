;;;; dx12_replay_api.lisp - backend-neutral present-replay-* facade parity & progs-async-* coexistence on DX12.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun dx12-replay-api-main ()
  (let ((dx *dx12gfx*) (p *present*))
    (progs-reset)
    (progs-async-reset)
    (present-dx12gfx-reset dx)
    (check "pc returns nil on dx12" (present-replay-pc) nil)
    (check "stage-cache 0 returns nil" (present-replay-stage-cache 0) nil)
    (check "stage-cache 1 returns nil" (present-replay-stage-cache 1) nil)
    (check "stage queries default to 0"
           (list (present-replay-stage-inputs 0 0)
                 (present-replay-stage-samplers 0 0)
                 (present-replay-stage-samplers 1 0)
                 (present-replay-stage-aux 1 0))
           '(0 0 0 0))
    (setf (dgx-made dx) 3 (dgx-failed dx) 1 (dgx-untranslated dx) 2
          (dgx-no-format dx) 4 (dgx-tex-decoded dx) 5)
    (check "counters read from dx12gfx"
           (list (present-replay-made)
                 (present-replay-failed)
                 (present-replay-untranslated)
                 (present-replay-no-format)
                 (present-replay-tex-decoded))
           '(3 1 2 4 5))
    (present-replay-add-untranslated 6)
    (present-replay-inc-failed)
    (check "add-untranslated and inc-failed mutate dx12gfx"
           (list (dgx-untranslated dx) (dgx-failed dx))
           '(8 2))
    (present-replay-set-vp-cache 11 #x100)
    (present-replay-set-fp-cache 22 #x200)
    (check "vp/fp cache accessors"
           (list (present-replay-vp-up) (present-replay-vp-off)
                 (present-replay-fp-up) (present-replay-fp-off))
           '(11 #x100 22 #x200))
    (present-replay-set-vb-count 4)
    (check "set-vb-count updates dgx-vb-count" (dgx-vb-count dx) 4)
    (check "tex-image defaults to 0" (present-replay-tex-image 0) 0)
    (check "srgb-by-view defaults to 0" (present-replay-srgb-by-view 0 7) 0)
    (check "shade-debug defaults to 0" (present-replay-shade-debug) 0)
    (check "topology matches triangle-list"
           (present-replay-topology (gfx-code topology triangle-list))
           (gfx-rewrite-topology (gfx-code topology triangle-list)))
    (check "vertex-format-ok-p returns bool"
           (not (not (present-replay-vertex-format-ok-p 0)))
           (/= (dx12-format-of 0 :vertex) 0))
    (check "target-at-for defaults to 0" (present-replay-target-at-for p #x1000 0 64 64) 0)
    (check "depth-target-at-p defaults to nil" (present-replay-depth-target-at-p p #x1000 64 64) nil)
    (check "record-readback defaults to 0" (present-replay-record-readback p 0 4 0) 0)
    ;; progs-async-* coexistence with present-dx12gfx-reset
    (let ((*progs-async-enabled* 1))
      (let ((slot (progs-async-enqueue #x1111 #x2222 0)))
        (check "progs-async enqueues slot" (< slot (+progs-async-cap+)) t)
        (check "progs-async pending count" (progs-async-pending-count) 1)
        (check "progs-async poll queued" (progs-async-poll #x1111 #x2222 0) (+progs-async-state-queued+))
        (let ((taken (progs-async-take-next)))
          (check "progs-async take-next matches slot" taken slot)
          (progs-async-complete taken #xABCD)
          (check "progs-async ready handle" (progs-async-handle taken) #xABCD)
          (check "progs-async poll ready" (progs-async-poll #x1111 #x2222 0) (+progs-async-state-ready+)))))
    (present-dx12gfx-reset dx)
    (check "reset clears replay counters"
           (list (present-replay-made) (present-replay-failed) (present-replay-untranslated)
                 (present-replay-vp-up) (present-replay-fp-up) (dgx-vb-count dx))
           '(0 0 0 0 0 0))
    (progs-async-reset))
  nil)

(dx12-replay-api-main)
