;;;; emitsem.lisp - round-trip verification: core:gfx -> emit.lisp -> host_dx12_* -> sem.lisp -> core:gfx.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.dx12)

(let* ((src-m (make-dx12-model))
       (dst-m (make-dx12-model))
       (g (dx12-model-gfx src-m))
       (dg (dx12-model-gfx dst-m))
       (a (dx12-model-arena dst-m)))
  ;; Populate canonical graphics state on SRC-M.
  (let ((gfx g))
    (setf (gs program 0 identity) #x101000
          (gs program 1 identity) #x202000
          (gs primitive topology) (gfx-code topology triangle-strip)
          (gs vertex-binding count) 1
          (gs vertex-binding 0 stride) 24
          (gs vertex-binding 0 input-rate) (gfx-code input-rate vertex)
          (gs vertex-binding 0 divisor) 1
          (gs vertex-buffer 0 address) #x800000
          (gs vertex-buffer 0 size) 4096
          (gs vertex-attribute 0 enable) 1
          (gs vertex-attribute 0 binding) 0
          (gs vertex-attribute 0 format) (dx12-value "DXGI_FORMAT_R32G32B32_FLOAT")
          (gs vertex-attribute 0 offset) 0
          (gs index address) #x900000
          (gs index size) 512
          (gs index type) (gfx-code index-type uint16)
          (gs viewport count) 1
          (gs viewport 0 x) 4.0
          (gs viewport 0 y) 8.0
          (gs viewport 0 width) 640.0
          (gs viewport 0 height) 480.0
          (gs viewport 0 min-depth) 0.0
          (gs viewport 0 max-depth) 1.0
          (gs scissor count) 1
          (gs scissor 0 x) 10
          (gs scissor 0 y) 12
          (gs scissor 0 width) 320
          (gs scissor 0 height) 240
          (gs raster polygon-mode-front) (gfx-code polygon-mode fill)
          (gs raster polygon-mode-back) (gfx-code polygon-mode fill)
          (gs raster cull-mode) (gfx-code cull-mode back)
          (gs raster front-face) (gfx-code front-face counter-clockwise)
          (gs raster depth-clip) 1
          (gs depth test) 1
          (gs depth write) 1
          (gs depth compare) (gfx-code compare-op less-or-equal)
          (gs stencil-face 0 reference) #x77
          (gs blend-constant r) 0.25
          (gs blend-constant g) 0.50
          (gs blend-constant b) 0.75
          (gs blend-constant a) 1.0
          (gs color-target count) 1
          (gs color-target 0 format) (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")
          (gs depth-target format) (dx12-value "DXGI_FORMAT_D32_FLOAT")
          (gs blend count) 1
          (gs blend 0 enable) 1
          (gs blend 0 src-color) (gfx-code blend-factor src-alpha)
          (gs blend 0 dst-color) (gfx-code blend-factor one-minus-src-alpha)
          (gs blend 0 color-op) (gfx-code blend-op add)
          (gs blend 0 src-alpha) (gfx-code blend-factor one)
          (gs blend 0 dst-alpha) (gfx-code blend-factor zero)
          (gs blend 0 alpha-op) (gfx-code blend-op add)
          (gs blend 0 write-mask) #xF
          (gs blend 0 write-enable) 1
          (gs multisample samples) 1
          (gs multisample sample-mask) #xFFFFFFFF
          (gs attachment 0 view) #x3000
          (gs depth-attachment view) #x4000
          (gs sampler 0 address-u) (gfx-code address-mode repeat)
          (gs sampler 0 address-v) (gfx-code address-mode clamp-to-edge)
          (gs sampler 0 address-w) (gfx-code address-mode clamp-to-edge)
          (gs sampler 0 min-filter) (gfx-code filter linear)
          (gs sampler 0 mag-filter) (gfx-code filter linear)
          (gs sampler 0 mipmap-mode) (gfx-code mipmap-mode linear)
          (gs sampler 0 max-lod) 8.0))

  ;; Emit into DST-M via host-dx12-* reference dispatch and trace.
  (let ((*dx12-reference-model* dst-m)
        (*dx12-trace* nil))
    (let* ((rs (dx12-emit-empty-root-signature a 1 (dx12-value "D3D12_ROOT_SIGNATURE_FLAG_ALLOW_INPUT_ASSEMBLER_INPUT_LAYOUT")))
           (pso (dx12-emit-graphics-pipeline a 1 rs g 128 64)))
      (dx12-emit-bind-root-signature 1 rs)
      (dx12-emit-bind-pipeline 1 pso)
      (dx12-emit-state a 1 g)
      (dx12-emit-clear-rtv a 1 #x3000 0.1 0.2 0.3 1.0 0 0 640 480)
      (dx12-emit-draw-indexed 1 (gfx-primitive-topology g) 36 1 0 0 0)
      (dx12-emit-sampler a 1 g 0 #x5000)
      (dx12-emit-srv a 1 #x6000 (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM") 4
                     (gfx-code component-swizzle r)
                     (gfx-code component-swizzle g)
                     (gfx-code component-swizzle b)
                     (gfx-code component-swizzle one)
                     #x5020)
      (format t "trace-calls: ~D~%" (length *dx12-trace*)))

    ;; Verify field-by-field equivalence between SRC-M and DST-M.
    (assert (= (gfx-ref dg program 0 identity) (gfx-ref g program 0 identity)))
    (assert (= (gfx-ref dg program 1 identity) (gfx-ref g program 1 identity)))
    (assert (= (gfx-primitive-topology dg) (gfx-primitive-topology g)))
    (assert (= (gfx-ref dg vertex-binding 0 stride) (gfx-ref g vertex-binding 0 stride)))
    (assert (= (gfx-ref dg vertex-buffer 0 address) (gfx-ref g vertex-buffer 0 address)))
    (assert (= (gfx-index-address dg) (gfx-index-address g)))
    (assert (= (gfx-index-type dg) (gfx-index-type g)))
    (assert (= (gfx-ref dg viewport 0 width) (gfx-ref g viewport 0 width)))
    (assert (= (gfx-ref dg viewport 0 height) (gfx-ref g viewport 0 height)))
    (assert (= (gfx-ref dg scissor 0 width) (gfx-ref g scissor 0 width)))
    (assert (= (gfx-ref dg scissor 0 height) (gfx-ref g scissor 0 height)))
    (assert (= (gfx-raster-cull-mode dg) (gfx-raster-cull-mode g)))
    (assert (= (gfx-depth-test dg) (gfx-depth-test g)))
    (assert (= (gfx-depth-compare dg) (gfx-depth-compare g)))
    (assert (= (gfx-ref dg stencil-face 0 reference) (gfx-ref g stencil-face 0 reference)))
    (assert (= (gfx-blend-constant-g dg) (gfx-blend-constant-g g)))
    (assert (= (gfx-ref dg blend 0 enable) (gfx-ref g blend 0 enable)))
    (assert (= (gfx-ref dg blend 0 src-color) (gfx-ref g blend 0 src-color)))
    (assert (= (gfx-ref dg color-target 0 format) (gfx-ref g color-target 0 format)))
    (assert (= (gfx-depth-target-format dg) (gfx-depth-target-format g)))
    (assert (= (gfx-ref dg attachment 0 view) (gfx-ref g attachment 0 view)))
    (assert (= (gfx-depth-attachment-view dg) (gfx-depth-attachment-view g)))
    (assert (= (gfx-draw-kind dg) (gfx-code draw-kind indexed)))
    (assert (= (gfx-draw-count dg) 36))
    ;; Verify index-buffer + index-offset fallback when index-address is 0.
    (let ((g2 g))
      (setf (gfx-index-address g2) 0
            (gfx-index-buffer g2) #xA00000
            (gfx-index-offset g2) #x40)
      (dx12-emit-state a 1 g2)
      (assert (= (gfx-index-address dg) #xA00040))
      (setf (gfx-index-address g2) #x900000
            (gfx-index-buffer g2) 0
            (gfx-index-offset g2) 0))
    (assert (equal (getf (gethash #x5000 (dx12-model-views dst-m)) :filter)
                   (dx12-value "D3D12_FILTER_MIN_MAG_MIP_LINEAR")))
    (format t "emit-sem-match: ok topo=~D cull=~D depth=~D draw=~D flt=#x~X map=#x~X~%"
            (gfx-primitive-topology dg) (gfx-raster-cull-mode dg) (gfx-depth-compare dg)
            (gfx-draw-count dg) (dx12-filter (gfx-code filter linear) (gfx-code filter linear)
                                             (gfx-code mipmap-mode linear) 1.0 0)
            (dx12-shader-component-mapping (gfx-code component-swizzle r)
                                           (gfx-code component-swizzle g)
                                           (gfx-code component-swizzle b)
                                           (gfx-code component-swizzle one)))))
