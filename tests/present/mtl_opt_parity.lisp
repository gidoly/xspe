;;;; mtl_opt_parity.lisp - Metal dynamic-state dirty bitmask, shared bufcache, and dirty-band texture upload tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun mtl-opt-parity-main ()
  (let ((p *present*) (a *present-arena*) (g (make-gfx)))
    (present-open 64 64 2)
    (present-frame p)

    ;; 1. Shared staged-buffer cache on Metal
    (present-stage-invalidate)
    (setf (pbc-hits *present-bufcache*) 0
          (pbc-misses *present-bufcache*) 0
          (pbc-invalidated *present-bufcache*) 0
          (pr-upload p) 1024)
    (multiple-value-bind (hit1 slot1) (present-bufcache-lookup p #x100000 256)
      (check "mtl bufcache miss 1" hit1 #xFFFFFFFF)
      (present-bufcache-store p #x100000 256 256 slot1)
      (multiple-value-bind (hit2 slot2) (present-bufcache-lookup p #x100000 256)
        (declare (ignore slot2))
        (check "mtl bufcache hit returns stored offset" hit2 256)
        (check "mtl bufcache hits = 1" (pbc-hits *present-bufcache*) 1))
      (present-stage-invalidate-range #x100040 32)
      (check "mtl bufcache surgical invalidate" (pbc-invalidated *present-bufcache*) 1)
      (multiple-value-bind (hit3 slot3) (present-bufcache-lookup p #x100000 256)
        (declare (ignore slot3))
        (check "mtl bufcache miss after invalidate" hit3 #xFFFFFFFF)))

    ;; 2. Dynamic-state dirty-group bitmask & counters on Metal
    (setf (pr-viewport-set p) 0 (pr-scissor-set p) 0 (pr-raster-set p) 0
          (pr-fill-set p) 0 (pr-stencil-ref-set p) 0 (pr-blend-const-set p) 0
          (pr-bias-set p) 0 (pr-depth-clip p) 0
          (pr-dyn-draws p) 0 (pr-dyn-emitted p) 0 (pr-dyn-skipped p) 0
          (gfx-ref g viewport count) 1
          (gfx-ref g viewport 0 x) 0.0 (gfx-ref g viewport 0 y) 0.0
          (gfx-ref g viewport 0 width) 64.0 (gfx-ref g viewport 0 height) 64.0
          (gfx-ref g viewport 0 min-depth) 0.0 (gfx-ref g viewport 0 max-depth) 1.0
          (gfx-ref g scissor count) 1
          (gfx-ref g scissor 0 x) 0 (gfx-ref g scissor 0 y) 0
          (gfx-ref g scissor 0 width) 64 (gfx-ref g scissor 0 height) 64
          (gfx-ref g raster cull-mode) 0 (gfx-ref g raster front-face) 1
          (gfx-ref g raster polygon-mode-front) 0 (gfx-ref g raster depth-clip) 1
          (gfx-ref g depth-bias enable) 0
          (gfx-ref g stencil-face 0 reference) 5 (gfx-ref g stencil-face 1 reference) 5
          (gfx-ref g blend-constant r) 0.0 (gfx-ref g blend-constant g) 0.0
          (gfx-ref g blend-constant b) 0.0 (gfx-ref g blend-constant a) 1.0)
    (let ((enc 1))
      (check "mtl dyn draw 1 emits vp|sc|raster|stencil|blend"
             (present-emit-dynamic-state p a enc g)
             (logior +present-dyn-vp+ +present-dyn-sc+ +present-dyn-raster+ +present-dyn-stencil+ +present-dyn-blend+))
      (check "mtl dyn draw 2 identical emits 0"
             (present-emit-dynamic-state p a enc g)
             0)
      (setf (gfx-ref g viewport 0 width) 32.0)
      (check "mtl dyn draw 3 viewport only"
             (present-emit-dynamic-state p a enc g)
             +present-dyn-vp+)
      (setf (gfx-ref g stencil-face 0 reference) 9)
      (check "mtl dyn draw 4 stencil only"
             (present-emit-dynamic-state p a enc g)
             +present-dyn-stencil+)
      (check "mtl dyn-draws = 4" (pr-dyn-draws p) 4)
      (check "mtl dyn-emitted = 7" (pr-dyn-emitted p) 7)
      (check "mtl dyn-skipped = 17" (pr-dyn-skipped p) 17))

    ;; 3. Partial dirty-band texture upload on Metal via shared texcache-dirty-row-band
    (texcache-reset)
    (let* ((base #x10000000)
           (size (* 8 1024 1024))
           (strip (* 32 (ash 512 4)))
           (slot (texcache-find base #x18116 2048 4096 1 1 1 4 0 size)))
      (texcache-set-image slot 11)
      (texcache-uploaded slot)
      (texcache-clear-dirty slot)
      (texcache-mark-dirty-range (+ base (* 4 strip) #x1000) #x1000)
      (multiple-value-bind (y0 bh)
          (present-texture-upload-band slot base size 4096 1 2048 4 0 1 2048 4096 1 0)
        (check "mtl bl strip-4 dirty band" (list y0 bh) '(512 128)))
      ;; Padding-only write on 200-row texture yields empty (0 0)
      (texcache-mark-dirty-range (+ base (* 2 strip)) 4096)
      (multiple-value-bind (y0 bh)
          (present-texture-upload-band slot base (* 3 strip) 200 1 2048 4 0 1 2048 200 1 0)
        (check "mtl bl padding-only dirty band" (list y0 bh) '(0 0))))

    (texcache-reset)
    (let* ((base #x20000000)
           (size (* 512 4096))
           (slot (texcache-find base #x18117 1024 512 1 1 0 0 4096 size)))
      (texcache-set-image slot 12)
      (texcache-uploaded slot)
      (texcache-clear-dirty slot)
      (texcache-mark-dirty-range (+ base (* 10 4096) 4095) (+ 4096 2))
      (multiple-value-bind (y0 bh)
          (present-texture-upload-band slot base size 512 0 4096 0 4096 1 1024 512 4 0)
        (check "mtl pitch rows 10..12 dirty band" (list y0 bh) '(10 3))))

    (present-close)
    (format t "PASS: mtl_opt_parity~%")))

(mtl-opt-parity-main)
