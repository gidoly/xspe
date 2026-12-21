;;;; replay_api.lisp - backend-neutral present-replay-* facade delegation checks (src/present/vkgfx.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun replay-api-main ()
  (let ((vx *vkgfx*) (p *present*))
    (present-vkgfx-reset vx 0)
    (present-reset p)
    (check "pc delegates to vgx-pc" (eq (present-replay-pc) (vgx-pc vx)) t)
    (check "stage-cache 0 delegates to vgx-vs-cache"
           (eq (present-replay-stage-cache 0) (vgx-vs-cache vx)) t)
    (check "stage-cache 1 delegates to vgx-fs-cache"
           (eq (present-replay-stage-cache 1) (vgx-fs-cache vx)) t)
    (setf (aref (sc-inputs (vgx-vs-cache vx)) 0) #x5A
          (aref (sc-samplers (vgx-vs-cache vx)) 0) #x0F
          (aref (sc-samplers (vgx-fs-cache vx)) 0) #xF0
          (aref (sc-aux (vgx-fs-cache vx)) 0) 7)
    (check "stage-inputs 0 0" (present-replay-stage-inputs 0 0) #x5A)
    (check "stage-samplers 0 0" (present-replay-stage-samplers 0 0) #x0F)
    (check "stage-samplers 1 0" (present-replay-stage-samplers 1 0) #xF0)
    (check "stage-aux 1 0" (present-replay-stage-aux 1 0) 7)
    (setf (vgx-made vx) 3 (vgx-failed vx) 1 (vgx-untranslated vx) 2
          (vgx-no-format vx) 4 (vgx-tex-decoded vx) 5)
    (check "counters read from vkgfx"
           (list (present-replay-made)
                 (present-replay-failed)
                 (present-replay-untranslated)
                 (present-replay-no-format)
                 (present-replay-tex-decoded))
           '(3 1 2 4 5))
    (present-replay-add-untranslated 6)
    (present-replay-inc-failed)
    (check "add-untranslated and inc-failed mutate vkgfx"
           (list (vgx-untranslated vx) (vgx-failed vx))
           '(8 2))
    (present-replay-set-vp-cache 11 #x100)
    (present-replay-set-fp-cache 22 #x200)
    (check "vp/fp cache accessors"
           (list (present-replay-vp-up) (present-replay-vp-off)
                 (present-replay-fp-up) (present-replay-fp-off))
           '(11 #x100 22 #x200))
    (present-replay-set-vb-count 4)
    (check "set-vb-count updates pc-vb-count" (pc-vb-count (vgx-pc vx)) 4)
    (setf (aref (pc-tex-image (vgx-pc vx)) 0) 99)
    (check "tex-image delegates to pc-tex-image" (present-replay-tex-image 0) 99)
    (check "srgb-by-view delegates"
           (list (present-replay-srgb-by-view 0 7) (present-replay-srgb-by-view 0 0))
           (list (present-vkgfx-srgb-by-view 0 7) (present-vkgfx-srgb-by-view 0 0)))
    (check "shade-debug delegates" (present-replay-shade-debug) (present-vkgfx-shade-debug))
    (check "topology delegates"
           (present-replay-topology (gfx-code topology triangle-list))
           (present-vkgfx-topology (gfx-code topology triangle-list)))
    (check "vertex-format-ok-p delegates"
           (present-replay-vertex-format-ok-p 0)
           (present-vkgfx-vertex-format-ok-p 0))
    (check "target-at-for delegates"
           (present-replay-target-at-for p #x1000 0 64 64)
           (present-vkgfx-target-at-for p #x1000 0 64 64))
    (check "depth-target-at-p delegates"
           (present-replay-depth-target-at-p p #x1000 64 64)
           (present-vkgfx-depth-target-at-p p #x1000 64 64))
    (present-vkgfx-reset vx 0))
  nil)

(replay-api-main)
