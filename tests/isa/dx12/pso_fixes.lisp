;;;; pso_fixes.lisp - unit tests for DX12 alpha blend factor sanitization,
;;;; non-UNDEFINED primitive topology resolution, and vertex-binding bounds.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.dx12)

;; ---- 1. Alpha blend factor sanitization (color -> alpha mapping) ----

(let ((pairs (list
              (cons (gfx-code blend-factor src-color)            (dx12-value "D3D12_BLEND_SRC_ALPHA"))
              (cons (gfx-code blend-factor one-minus-src-color)  (dx12-value "D3D12_BLEND_INV_SRC_ALPHA"))
              (cons (gfx-code blend-factor dst-color)            (dx12-value "D3D12_BLEND_DEST_ALPHA"))
              (cons (gfx-code blend-factor one-minus-dst-color)  (dx12-value "D3D12_BLEND_INV_DEST_ALPHA"))
              (cons (gfx-code blend-factor src1-color)           (dx12-value "D3D12_BLEND_SRC1_ALPHA"))
              (cons (gfx-code blend-factor one-minus-src1-color) (dx12-value "D3D12_BLEND_INV_SRC1_ALPHA"))
              (cons (gfx-code blend-factor src-alpha)            (dx12-value "D3D12_BLEND_SRC_ALPHA"))
              (cons (gfx-code blend-factor one-minus-src-alpha)  (dx12-value "D3D12_BLEND_INV_SRC_ALPHA"))
              (cons (gfx-code blend-factor dst-alpha)            (dx12-value "D3D12_BLEND_DEST_ALPHA"))
              (cons (gfx-code blend-factor one-minus-dst-alpha)  (dx12-value "D3D12_BLEND_INV_DEST_ALPHA"))
              (cons (gfx-code blend-factor zero)                 (dx12-value "D3D12_BLEND_ZERO"))
              (cons (gfx-code blend-factor one)                  (dx12-value "D3D12_BLEND_ONE")))))
  (dolist (p pairs)
    (let ((got (dx12-alpha-blend-factor (car p) (dx12-value "D3D12_BLEND_ONE"))))
      (unless (= got (cdr p))
        (error "dx12_pso_fixes: alpha blend factor ~D -> ~D, expected ~D"
               (car p) got (cdr p))))))

;; Unknown blend factor falls back to supplied default (never 0)
(let ((got (dx12-alpha-blend-factor 255 (dx12-value "D3D12_BLEND_ZERO"))))
  (unless (= got (dx12-value "D3D12_BLEND_ZERO"))
    (error "dx12_pso_fixes: unknown alpha blend factor -> ~D, expected ZERO" got)))

;; End-to-end Dx12GraphicsPipelineDesc emission check for SrcBlendAlpha/DestBlendAlpha
(let ((a (make-dx12-arena))
      (g (make-gfx))
      (captured-src-a 0)
      (captured-dst-a 0)
      (captured-topo-type 0))
  (dx12a-init a)
  (let ((gfx g))
    (setf (gs color-target count) 1
          (gs color-target 0 format) (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")
          (gs blend count) 1
          (gs blend 0 enable) 1
          (gs blend 0 src-color) (gfx-code blend-factor src-color)
          (gs blend 0 dst-color) (gfx-code blend-factor one-minus-dst-color)
          (gs blend 0 src-alpha) (gfx-code blend-factor src-color)
          (gs blend 0 dst-alpha) (gfx-code blend-factor one-minus-dst-color)
          (gs blend 0 write-enable) 1
          (gs blend 0 write-mask) #xF
          (gs primitive topology) (gfx-code topology quad-list)
          ;; Out-of-range binding slot should be ignored without OOB trap
          (gs vertex-attribute 0 enable) 1
          (gs vertex-attribute 0 binding) 20))
  ;; Capture the emitted desc before returning a dummy PSO handle
  (let ((*dx12-reference-model* nil))
    (let ((orig (symbol-function 'host-dx12-create-graphics-pipeline-state)))
      (unwind-protect
           (progn
             (setf (symbol-function 'host-dx12-create-graphics-pipeline-state)
                   (lambda (dev desc)
                     (declare (ignore dev))
                     (let* ((rt-base (+ desc (dx12-offsetof "Dx12GraphicsPipelineDesc" "rt_blend")))
                            (rb0 (dx12-elt "Dx12RtBlendDesc" rt-base 0)))
                       (setq captured-src-a (dx12-read a "Dx12RtBlendDesc" rb0 :src-blend-alpha)
                             captured-dst-a (dx12-read a "Dx12RtBlendDesc" rb0 :dest-blend-alpha)
                             captured-topo-type (dx12-read a "Dx12GraphicsPipelineDesc" desc :primitive-topology-type)))
                     1))
             (dx12-emit-graphics-pipeline a 1 2 g 64 64))
        (setf (symbol-function 'host-dx12-create-graphics-pipeline-state) orig))))
  (unless (= captured-src-a (dx12-value "D3D12_BLEND_SRC_ALPHA"))
    (error "dx12_pso_fixes: emitted SrcBlendAlpha=~D, expected SRC_ALPHA (5)" captured-src-a))
  (unless (= captured-dst-a (dx12-value "D3D12_BLEND_INV_DEST_ALPHA"))
    (error "dx12_pso_fixes: emitted DestBlendAlpha=~D, expected INV_DEST_ALPHA (8)" captured-dst-a))
  (unless (= captured-topo-type (dx12-value "D3D12_PRIMITIVE_TOPOLOGY_TYPE_TRIANGLE"))
    (error "dx12_pso_fixes: quad-list PSO topology-type=~D, expected TRIANGLE (3)" captured-topo-type)))

;; ---- 2. Primitive topology resolution (never UNDEFINED, matches PSO type) ----

(let ((all-topos (list
                  (gfx-code topology point-list)
                  (gfx-code topology line-list)
                  (gfx-code topology line-strip)
                  (gfx-code topology triangle-list)
                  (gfx-code topology triangle-strip)
                  (gfx-code topology triangle-fan)
                  (gfx-code topology line-list-with-adjacency)
                  (gfx-code topology line-strip-with-adjacency)
                  (gfx-code topology triangle-list-with-adjacency)
                  (gfx-code topology triangle-strip-with-adjacency)
                  (gfx-code topology patch-list)
                  (gfx-code topology quad-list)
                  (gfx-code topology quad-strip)
                  (gfx-code topology polygon)
                  (gfx-code topology line-loop)
                  (gfx-code topology rectangle-list)
                  99)))
  (dolist (topo all-topos)
    (let ((d3d-topo (dx12-resolve-topology topo))
          (d3d-type (dx12-resolve-topology-type topo)))
      (when (= d3d-topo (dx12-value "D3D_PRIMITIVE_TOPOLOGY_UNDEFINED"))
        (error "dx12_pso_fixes: topology ~D resolved to D3D_PRIMITIVE_TOPOLOGY_UNDEFINED" topo))
      (when (= d3d-type (dx12-value "D3D12_PRIMITIVE_TOPOLOGY_TYPE_UNDEFINED"))
        (error "dx12_pso_fixes: topology ~D resolved to D3D12_PRIMITIVE_TOPOLOGY_TYPE_UNDEFINED" topo))
      ;; Check consistency between IASetPrimitiveTopology and PSO PrimitiveTopologyType
      (let ((expected-type
              (cond
                ((= d3d-topo (dx12-value "D3D_PRIMITIVE_TOPOLOGY_POINTLIST"))
                 (dx12-value "D3D12_PRIMITIVE_TOPOLOGY_TYPE_POINT"))
                ((or (= d3d-topo (dx12-value "D3D_PRIMITIVE_TOPOLOGY_LINELIST"))
                     (= d3d-topo (dx12-value "D3D_PRIMITIVE_TOPOLOGY_LINESTRIP"))
                     (= d3d-topo (dx12-value "D3D_PRIMITIVE_TOPOLOGY_LINELIST_ADJ"))
                     (= d3d-topo (dx12-value "D3D_PRIMITIVE_TOPOLOGY_LINESTRIP_ADJ")))
                 (dx12-value "D3D12_PRIMITIVE_TOPOLOGY_TYPE_LINE"))
                (t (dx12-value "D3D12_PRIMITIVE_TOPOLOGY_TYPE_TRIANGLE")))))
        (unless (= d3d-type expected-type)
          (error "dx12_pso_fixes: topology ~D -> d3d-topo=~D, d3d-type=~D (expected ~D)"
                 topo d3d-topo d3d-type expected-type))))))

(format t "dx12_pso_fixes: alpha blend sanitization, topology resolution, and bounds checks ok~%")
