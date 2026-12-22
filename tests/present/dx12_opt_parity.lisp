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

    ;; 4. Hybrid 18-bank CBV root signature + CBV descriptor table + progs refusal tracking
    (present-dx12-trace-reset t)
    (multiple-value-bind (rs saved) (present-dx12-build-gfx-root-sig p 18 20)
      (check "dx12 18-bank root sig built" (/= rs 0) t)
      (check "dx12 18-bank texture slots = 28 29"
             (not (null (member '("texture-slots" 28 29) *present-dx12-trace* :test #'equal))) t)
      (setf (gfx-ref g constant-buffer 0 address) #x600000
            (gfx-ref g constant-buffer 0 size) 256
            (gfx-ref g constant-buffer 14 address) #x601000
            (gfx-ref g constant-buffer 14 size) 512
            (gfx-ref g constant-buffer 17 address) #x602000
            (gfx-ref g constant-buffer 17 size) 128
            (gfx-ref g constant-buffer 87 address) #x603000
            (gfx-ref g constant-buffer 87 size) 256)
      (present-dx12-trace-reset t)
      (check "dx12 18-bank vs bind ok"
             (present-bind-constants p g 0 18 (logior 1 (ash 1 14) (ash 1 17)) 0) 1)
      (check "dx12 18-bank vs cbv table slot 31"
             (not (null (member '("bind-cbv-table" 31 0 4) *present-dx12-trace* :test #'equal))) t)
      (check "dx12 18-bank vs cbv table bank 14 size = 512" (aref *present-cbv-tbl-sz* 0) 512)
      (check "dx12 18-bank vs cbv table bank 15 zero size = 256" (aref *present-cbv-tbl-sz* 1) 256)
      (check "dx12 18-bank vs cbv table bank 17 aligned size = 256" (aref *present-cbv-tbl-sz* 3) 256)
      (present-dx12-trace-reset t)
      (check "dx12 18-bank ps bind ok"
             (present-bind-constants p g 72 18 (ash 1 15) 18) 1)
      (check "dx12 18-bank ps cbv table slot 32"
             (not (null (member '("bind-cbv-table" 32 1 4) *present-dx12-trace* :test #'equal))) t)
      (present-dx12-trace-reset t)
      (check "dx12 18-bank inline-only bind ok"
             (present-bind-constants p g 0 18 1 0) 1)
      (check "dx12 18-bank inline-only skips cbv table"
             (null (find-if (lambda (e) (and (consp e) (equal (car e) "bind-cbv-table"))) *present-dx12-trace*)) t)
      (setf (pr-root-sig p) saved)
      (host-dx12-release rs))

    (progs-reset)
    (let ((*progs-verbose* 0))
      (progs-note-refusal #x1000 0 0 253 #x30000))
    (check "progs refusal count why=253" (aref (pgc-why-counts *progs*) 253) 1)
    (progs-reset)
    (check "progs refusal reset why=253" (aref (pgc-why-counts *progs*) 253) 0)

    ;; 4b. core:gfx Y-up flip predicate + 64-bit progs key preservation (bit 40 flip-y)
    (let ((vg (make-gfx)))
      (setf (gfx-ref vg viewport count) 1
            (gfx-ref vg viewport 0 x) 0.0 (gfx-ref vg viewport 0 y) 0.0
            (gfx-ref vg viewport 0 width) 64.0 (gfx-ref vg viewport 0 height) 64.0)
      (check "gfx-viewport-y-up-flip-p positive height = 1" (gfx-viewport-y-up-flip-p vg) 1)
      (setf (gfx-ref vg viewport 0 y) 64.0 (gfx-ref vg viewport 0 height) -64.0)
      (check "gfx-viewport-y-up-flip-p negative height = 0" (gfx-viewport-y-up-flip-p vg) 0)
      (gfx-normalize-viewports vg)
      (check "gfx-normalize-viewports negative height y = 0.0" (= (gfx-ref vg viewport 0 y) 0.0) t)
      (check "gfx-normalize-viewports negative height h = 64.0" (= (gfx-ref vg viewport 0 height) 64.0) t))
    (progs-reset)
    (let* ((k0 #x0000000000000001)
           (k1 (logior k0 (ash 1 40)))
           (i0 (present-dx12gfx-store-prog #x300000 0 0 k0 #x1111 101 0 0))
           (i1 (present-dx12gfx-store-prog #x300000 0 0 k1 #x2222 202 0 0)))
      (check "dx12 progs u64 key separates flip-y bit 40" (/= i0 i1) t)
      (check "dx12 progs find flip-y=0 handle" (progs-handle (progs-find #x300000 0 0 k0)) 101)
      (check "dx12 progs find flip-y=1 handle" (progs-handle (progs-find #x300000 0 0 k1)) 202))
    (progs-reset)

    ;; 5. NULL PSO guard: failed CreateGraphicsPipelineState skips draw and never binds NULL PSO
    (let ((pso-bind-calls 0)
          (draw-calls 0)
          (skips-before (pr-skipped p))
          (draws-before (pr-draws p))
          (orig-create (symbol-function 'host-dx12-create-graphics-pipeline-state))
          (orig-bind (symbol-function 'host-dx12-cmd-set-pipeline-state))
          (orig-draw (symbol-function 'host-dx12-cmd-draw-instanced)))
      (setf (pr-pipeline p) 0)
      (setf (gfx-ref g color-target count) 1
            (gfx-ref g color-target 0 format) (dx12-value "DXGI_FORMAT_R16G16B16A16_FLOAT")
            (gfx-ref g primitive topology) (gfx-code topology triangle-list))
      (unwind-protect
           (progn
             (setf (symbol-function 'host-dx12-create-graphics-pipeline-state)
                   (lambda (dev desc) (declare (ignore dev desc)) 0)
                   (symbol-function 'host-dx12-cmd-set-pipeline-state)
                   (lambda (cmd pso) (declare (ignore cmd pso)) (incf pso-bind-calls) nil)
                   (symbol-function 'host-dx12-cmd-draw-instanced)
                   (lambda (cmd vc ic fv bi) (declare (ignore cmd vc ic fv bi)) (incf draw-calls) nil))
             (check "dx12 null-pso present-pipeline returns 0" (present-pipeline g) 0)
             (check "dx12 null-pso skips draw-call" (present-draw-call g 3 1 0 0 0 0 0 0) 0))
        (setf (symbol-function 'host-dx12-create-graphics-pipeline-state) orig-create
              (symbol-function 'host-dx12-cmd-set-pipeline-state) orig-bind
              (symbol-function 'host-dx12-cmd-draw-instanced) orig-draw))
      (check "dx12 null-pso never calls SetPipelineState" pso-bind-calls 0)
      (check "dx12 null-pso never calls DrawInstanced" draw-calls 0)
      (check "dx12 null-pso increments skipped counter" (> (pr-skipped p) skips-before) t)
      (check "dx12 null-pso does not increment draws" (pr-draws p) draws-before))

    ;; 6. Repacked vertex attribute (xfm=1) and unaligned vertex stride padding (6 -> 8)
    (let ((repack-code (loop for f in *texfmts*
                             when (and (not (tf-host f)) (member :vertex (tf-usage f))
                                       (/= (dx12-format-of (tf-code f) :vertex) 0)
                                       (= (dx12-format-transform (tf-code f) :vertex) 1)
                                       (> (dx12-format-host-bytes (tf-code f) :vertex) 0))
                             return (tf-code f)))
          (native-code (loop for f in *texfmts*
                             when (and (not (tf-host f)) (member :vertex (tf-usage f))
                                       (/= (dx12-format-of (tf-code f) :vertex) 0)
                                       (= (dx12-format-transform (tf-code f) :vertex) 0)
                                       (= (dx12-vertex-format-align (dx12-format-of (tf-code f) :vertex)) 4))
                             return (tf-code f))))
      (when (and repack-code native-code)
        (let ((vg (make-gfx)))
          (setf (gfx-ref vg draw kind) (gfx-code draw-kind direct)
                (gfx-ref vg draw count) 4
                (gfx-ref vg draw first) 0
                (gfx-ref vg draw instances) 1
                (gfx-ref vg vertex-binding count) 2
                (gfx-ref vg vertex-binding 0 stride) 6
                (gfx-ref vg vertex-binding 1 stride) 4
                (gfx-ref vg vertex-attribute 0 enable) 1
                (gfx-ref vg vertex-attribute 0 binding) 0
                (gfx-ref vg vertex-attribute 0 format) native-code
                (gfx-ref vg vertex-attribute 1 enable) 1
                (gfx-ref vg vertex-attribute 1 binding) 1
                (gfx-ref vg vertex-attribute 1 format) repack-code
                (gfx-ref vg vertex-buffer 0 address) #x300000
                (gfx-ref vg vertex-buffer 0 size) 64
                (gfx-ref vg vertex-buffer 1 address) #x310000
                (gfx-ref vg vertex-buffer 1 size) 64)
          (check "dx12 stage-inputs repacks xfm=1 + pads stride 6" (present-stage-inputs p vg) 1)
          (check "dx12 unaligned stride 6 padded to 8" (gfx-ref vg vertex-binding 0 stride) 8)
          (check "dx12 repacked attr format translated" (gfx-ref vg vertex-attribute 1 format)
                 (dx12-format-of repack-code :vertex))
          (check "dx12 repacked binding stride set to host bytes" (gfx-ref vg vertex-binding 1 stride)
                 (dx12-format-host-bytes repack-code :vertex)))))

    ;; 7. Duplicate color target address deduplication in present-pass-targets
    (let ((cfmt (loop for f in *texfmts*
                      when (and (not (tf-host f)) (member :color (tf-usage f))
                                (/= (present-target-format (tf-code f) 0) 0))
                      return (tf-code f))))
      (when cfmt
        (let ((pg (make-gfx)))
          (setf (gfx-ref pg pass width) 64
                (gfx-ref pg pass height) 64
                (gfx-ref pg color-target count) 2
                (gfx-ref pg attachment 0 address) #x400000
                (gfx-ref pg color-target 0 format) cfmt
                (gfx-ref pg attachment 1 address) #x400000
                (gfx-ref pg color-target 1 format) cfmt)
          (multiple-value-bind (why img) (present-pass-targets p pg)
            (check "dx12 pass-targets dup addr succeeds" why 1)
            (check "dx12 pass-targets slot 0 bound" (/= img 0) t)
            (check "dx12 pass-targets slot 1 deduped to format 0" (gfx-ref pg color-target 1 format) 0)
            (check "dx12 pass-targets slot 1 deduped to view 0" (gfx-ref pg attachment 1 view) 0)))))

    (present-close)
    (format t "PASS: dx12_opt_parity~%")))

(dx12-opt-parity-main)
