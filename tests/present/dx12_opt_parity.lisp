;;;; dx12_opt_parity.lisp - DX12 staged-buffer cache, cbuf dedup/continuation/elision, and dynamic-state bitmask tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *dx12-test-put-calls* 0)
(defparameter *dx12-test-get-calls* 0)

(defun present-guest-put (at address bytes)
  (declare (type u32 at bytes) (type u64 address) (ignorable at))
  (setq *dx12-test-put-calls* (+ *dx12-test-put-calls* 1))
  (if (and (/= address 0) (> bytes 0)) 1 0))

(defun present-guest-get (address bytes)
  (declare (type u64 address) (type u32 bytes))
  (setq *dx12-test-get-calls* (+ *dx12-test-get-calls* 1))
  (let ((s *present-guest-scratch*))
    (dotimes (k (min bytes 262144))
      (setf (aref s k) 0)))
  (if (and (/= address 0) (> bytes 0)) 1 0))

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun dx12-opt-parity-main ()
  (let ((p *present*) (g (make-gfx)))
    (present-open 64 64 2)
    (present-frame p)

    ;; 1. Staged-buffer cache in present-stage-inputs (VB + IB)
    (let ((vfmt (dx12-value "DXGI_FORMAT_R32G32B32A32_FLOAT")))
      (declare (ignore vfmt))
      (let ((fmt-code (loop for f in *texfmts*
                            when (and (not (tf-host f)) (member :vertex (tf-usage f))
                                      (/= (dx12-format-of (tf-code f) :vertex) 0)
                                      (= (dx12-format-transform (tf-code f) :vertex) 0))
                            return (tf-code f))))
        (check "found valid dx12 vertex format" (not (null fmt-code)) t)
        (flet ((setup-draw-inputs ()
                 (setf (gfx-ref g draw kind) (gfx-code draw-kind indexed)
                       (gfx-ref g draw count) 6
                       (gfx-ref g draw first) 0
                       (gfx-ref g draw vertex-offset) 0
                       (gfx-ref g vertex-binding count) 1
                       (gfx-ref g vertex-binding 0 stride) 16
                       (gfx-ref g vertex-attribute 0 enable) 1
                       (gfx-ref g vertex-attribute 0 binding) 0
                       (gfx-ref g vertex-attribute 0 format) fmt-code
                       (gfx-ref g vertex-buffer 0 address) #x100000
                       (gfx-ref g vertex-buffer 0 size) 256
                       (gfx-ref g index type) (gfx-code index-type uint16)
                       (gfx-ref g index address) #x200000
                       (gfx-ref g index size) 12)))
          (setq *dx12-test-put-calls* 0 *present-input-hits* 0)
          (setf (pbc-hits *present-bufcache*) 0
                (pbc-misses *present-bufcache*) 0
                (pbc-invalidated *present-bufcache*) 0)
          (setup-draw-inputs)
          (check "dx12 stage-inputs draw 1 ok" (present-stage-inputs p g) 1)
          (let ((vb1 (gfx-ref g vertex-buffer 0 address))
                (ib1 (gfx-ref g index address))
                (up1 (pr-upload p)))
            (check "dx12 stage-inputs draw 1 copied 2" *dx12-test-put-calls* 2)
            (check "dx12 bufcache active = 2" (pbc-active *present-bufcache*) 2)
            ;; Draw 2 with same VB/IB reuses exact GPU VAs with 0 copies
            (setup-draw-inputs)
            (check "dx12 stage-inputs draw 2 ok" (present-stage-inputs p g) 1)
            (check "dx12 stage-inputs draw 2 vb va reused" (gfx-ref g vertex-buffer 0 address) vb1)
            (check "dx12 stage-inputs draw 2 ib va reused" (gfx-ref g index address) ib1)
            (check "dx12 stage-inputs draw 2 upload unchanged" (pr-upload p) up1)
            (check "dx12 stage-inputs draw 2 zero copies" *dx12-test-put-calls* 2)
            (check "dx12 stage-inputs hits = 2" *present-input-hits* 2)
            ;; Surgical invalidation of VB only
            (present-stage-invalidate-range #x100000 64)
            (check "dx12 surgical invalidate leaves IB active" (pbc-active *present-bufcache*) 1)
            (check "dx12 surgical invalidated count = 1" (pbc-invalidated *present-bufcache*) 1)
            (setup-draw-inputs)
            (check "dx12 stage-inputs draw 3 ok" (present-stage-inputs p g) 1)
            (check "dx12 stage-inputs draw 3 copied only VB (1)" *dx12-test-put-calls* 3)
            (check "dx12 stage-inputs draw 3 ib still reused" (gfx-ref g index address) ib1)
            ;; Upload epoch bump invalidates everything
            (present-reset-upload p)
            (setup-draw-inputs)
            (check "dx12 stage-inputs after epoch bump ok" (present-stage-inputs p g) 1)
            (check "dx12 stage-inputs after epoch bump copied 2" *dx12-test-put-calls* 5)))))

    ;; 2. Constant-buffer intra-draw VS/PS dedup, cross-draw continuation, and root-slot elision
    (present-cbuf-invalidate)
    (setf (pcb-hits *present-cbufcache*) 0
          (pcb-misses *present-cbufcache*) 0
          (pcb-dedups *present-cbufcache*) 0
          (pcb-bind-skipped *present-cbufcache*) 0
          (pcb-invalidated *present-cbufcache*) 0
          (gfx-ref g constant-buffer 0 address) #x500000
          (gfx-ref g constant-buffer 0 size) 256
          (gfx-ref g constant-buffer 1 address) #x501000
          (gfx-ref g constant-buffer 1 size) 128
          (gfx-ref g constant-buffer 72 address) #x500000
          (gfx-ref g constant-buffer 72 size) 256)
    (let ((puts-before *dx12-test-put-calls*))
      (check "dx12 cbuf vs bind draw 1" (present-bind-constants p g 0 15 3 0) 1)
      (check "dx12 cbuf ps bind draw 1" (present-bind-constants p g 72 15 1 15) 1)
      (check "dx12 cbuf intra-draw dedup saved 1 copy" *dx12-test-put-calls* (+ puts-before 2))
      (check "dx12 cbuf dedup counter = 1" (pcb-dedups *present-cbufcache*) 1)
      ;; Advance draw counter -> draw 2 hits cross-draw continuation cache AND elides all 3 root binds
      (setf (pr-draws p) (+ (pr-draws p) 1))
      (let ((up-before (pr-upload p)))
        (check "dx12 cbuf vs bind draw 2" (present-bind-constants p g 0 15 3 0) 1)
        (check "dx12 cbuf ps bind draw 2" (present-bind-constants p g 72 15 1 15) 1)
        (check "dx12 cbuf draw 2 zero upload growth" (pr-upload p) up-before)
        (check "dx12 cbuf draw 2 zero copies" *dx12-test-put-calls* (+ puts-before 2))
        (check "dx12 cbuf draw 2 continuation hits = 3" (pcb-hits *present-cbufcache*) 3)
        (check "dx12 cbuf draw 2 root binds skipped = 3" (pcb-bind-skipped *present-cbufcache*) 3))
      ;; Surgical invalidation of bank 1 (#x501000) only
      (present-cbuf-invalidate-range #x501040 16)
      (check "dx12 cbuf surgical invalidated = 1" (pcb-invalidated *present-cbufcache*) 1)
      (setf (pr-draws p) (+ (pr-draws p) 1))
      (check "dx12 cbuf vs bind draw 3" (present-bind-constants p g 0 15 3 0) 1)
      (check "dx12 cbuf draw 3 copied only invalidated bank (1)" *dx12-test-put-calls* (+ puts-before 3)))

    ;; 3. Dynamic-state dirty-group bitmask & elision counters
    (present-invalidate-dyn-state p)
    (setf (pr-dyn-draws p) 0 (pr-dyn-emitted p) 0 (pr-dyn-skipped p) 0
          (gfx-ref g viewport count) 1
          (gfx-ref g viewport 0 x) 0.0 (gfx-ref g viewport 0 y) 0.0
          (gfx-ref g viewport 0 width) 64.0 (gfx-ref g viewport 0 height) 64.0
          (gfx-ref g viewport 0 min-depth) 0.0 (gfx-ref g viewport 0 max-depth) 1.0
          (gfx-ref g scissor count) 1
          (gfx-ref g scissor 0 x) 0 (gfx-ref g scissor 0 y) 0
          (gfx-ref g scissor 0 width) 64 (gfx-ref g scissor 0 height) 64
          (gfx-ref g primitive topology) (gfx-code topology triangle-list)
          (gfx-ref g blend-constant r) 0.0 (gfx-ref g blend-constant g) 0.0
          (gfx-ref g blend-constant b) 0.0 (gfx-ref g blend-constant a) 1.0
          (gfx-ref g stencil-face 0 reference) 7)
    (let ((ar (pr-arena p)) (cmd (pr-cmd p)))
      (check "dx12 dyn draw 1 emits all 5 groups"
             (present-emit-dynamic-state p ar cmd g)
             (logior +present-dyn-vp+ +present-dyn-sc+ +present-dyn-raster+ +present-dyn-stencil+ +present-dyn-blend+))
      (check "dx12 dyn draw 2 identical emits 0"
             (present-emit-dynamic-state p ar cmd g)
             0)
      (setf (gfx-ref g scissor 0 width) 32)
      (check "dx12 dyn draw 3 scissor only"
             (present-emit-dynamic-state p ar cmd g)
             +present-dyn-sc+)
      (setf (gfx-ref g blend-constant r) 0.5)
      (check "dx12 dyn draw 4 blend only"
             (present-emit-dynamic-state p ar cmd g)
             +present-dyn-blend+)
      (check "dx12 dyn-draws = 4" (pr-dyn-draws p) 4)
      (check "dx12 dyn-emitted = 7" (pr-dyn-emitted p) 7)
      (check "dx12 dyn-skipped = 13" (pr-dyn-skipped p) 13))

    (present-close)
    (format t "PASS: dx12_opt_parity~%")))

(dx12-opt-parity-main)
