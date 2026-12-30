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
    (let* ((patch-p (= topo (gfx-code topology patch-list)))
           (d3d-topo (if patch-p (dx12-resolve-topology topo 3) (dx12-resolve-topology topo)))
           (d3d-type (dx12-resolve-topology-type topo)))
      (when (= d3d-topo (dx12-value "D3D_PRIMITIVE_TOPOLOGY_UNDEFINED"))
        (error "dx12_pso_fixes: topology ~D resolved to D3D_PRIMITIVE_TOPOLOGY_UNDEFINED" topo))
      (when (= d3d-type (dx12-value "D3D12_PRIMITIVE_TOPOLOGY_TYPE_UNDEFINED"))
        (error "dx12_pso_fixes: topology ~D resolved to D3D12_PRIMITIVE_TOPOLOGY_TYPE_UNDEFINED" topo))
      (when patch-p
        (unless (= d3d-topo 35)
          (error "dx12_pso_fixes: patch-list(3) -> d3d-topo=~D, expected 35 (3_CONTROL_POINT_PATCHLIST)" d3d-topo))
        (unless (= d3d-type (dx12-value "D3D12_PRIMITIVE_TOPOLOGY_TYPE_PATCH"))
          (error "dx12_pso_fixes: patch-list -> d3d-type=~D, expected PATCH (4)" d3d-type))
        (let ((fallback (dx12-resolve-topology topo 0)))
          (unless (= fallback (dx12-value "D3D_PRIMITIVE_TOPOLOGY_TRIANGLELIST"))
            (error "dx12_pso_fixes: patch-list(0) fallback -> ~D, expected TRIANGLELIST (4)" fallback))))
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
                ((and (>= d3d-topo 33) (<= d3d-topo 64))
                 (dx12-value "D3D12_PRIMITIVE_TOPOLOGY_TYPE_PATCH"))
                (t (dx12-value "D3D12_PRIMITIVE_TOPOLOGY_TYPE_TRIANGLE")))))
        (unless (= d3d-type expected-type)
          (error "dx12_pso_fixes: topology ~D -> d3d-topo=~D, d3d-type=~D (expected ~D)"
                 topo d3d-topo d3d-type expected-type))))))

;; ---- 3. Input layout format validation & alignment (CreateInputLayout id=61 guard) ----

(let ((align-pairs (list
                    (cons 0 0)
                    (cons (dx12-value "DXGI_FORMAT_D32_FLOAT") 0)
                    (cons (dx12-value "DXGI_FORMAT_BC1_UNORM") 0)
                    (cons (dx12-value "DXGI_FORMAT_R8_UNORM") 1)
                    (cons (dx12-value "DXGI_FORMAT_R16_FLOAT") 2)
                    (cons (dx12-value "DXGI_FORMAT_R8G8_UNORM") 2)
                    (cons (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM") 4)
                    (cons (dx12-value "DXGI_FORMAT_R16G16_FLOAT") 4)
                    (cons (dx12-value "DXGI_FORMAT_R16G16B16A16_FLOAT") 4)
                    (cons (dx12-value "DXGI_FORMAT_R32G32B32_FLOAT") 4)
                    (cons (dx12-value "DXGI_FORMAT_R10G10B10A2_UNORM") 4))))
  (dolist (p align-pairs)
    (let ((got (dx12-vertex-format-align (car p))))
      (unless (= got (cdr p))
        (error "dx12_pso_fixes: vertex format ~D align=~D, expected ~D"
               (car p) got (cdr p))))))

(let ((a (make-dx12-arena))
      (g (make-gfx))
      (captured-nelems 0)
      (captured-elems nil))
  (dx12a-init a)
  (let ((gfx g))
    (setf (gs color-target count) 1
          (gs color-target 0 format) (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")
          (gs primitive topology) (gfx-code topology triangle-list)
          ;; Attr 0: format=0 (DXGI_FORMAT_UNKNOWN) -> must be skipped
          (gs vertex-attribute 0 enable) 1
          (gs vertex-attribute 0 binding) 0
          (gs vertex-attribute 0 format) 0
          (gs vertex-attribute 0 offset) 2
          ;; Attr 1: non-vertex depth format -> must be skipped
          (gs vertex-attribute 1 enable) 1
          (gs vertex-attribute 1 binding) 0
          (gs vertex-attribute 1 format) (dx12-value "DXGI_FORMAT_D32_FLOAT")
          (gs vertex-attribute 1 offset) 0
          ;; Attr 2: R32G32B32_FLOAT at misaligned offset 2 -> aligned to 0
          (gs vertex-attribute 2 enable) 1
          (gs vertex-attribute 2 binding) 0
          (gs vertex-attribute 2 format) (dx12-value "DXGI_FORMAT_R32G32B32_FLOAT")
          (gs vertex-attribute 2 offset) 2
          ;; Attr 3: R8G8B8A8_UNORM at misaligned offset 14 -> aligned to 12
          (gs vertex-attribute 3 enable) 1
          (gs vertex-attribute 3 binding) 0
          (gs vertex-attribute 3 format) (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")
          (gs vertex-attribute 3 offset) 14
          ;; Attr 4: R16_FLOAT at misaligned offset 13 -> aligned to 12
          (gs vertex-attribute 4 enable) 1
          (gs vertex-attribute 4 binding) 0
          (gs vertex-attribute 4 format) (dx12-value "DXGI_FORMAT_R16_FLOAT")
          (gs vertex-attribute 4 offset) 13
          ;; Attr 5: R8_UNORM at offset 13 -> stays 13 (1-byte aligned)
          (gs vertex-attribute 5 enable) 1
          (gs vertex-attribute 5 binding) 0
          (gs vertex-attribute 5 format) (dx12-value "DXGI_FORMAT_R8_UNORM")
          (gs vertex-attribute 5 offset) 13
          ;; Attr 6: D3D12_APPEND_ALIGNED_ELEMENT (#xFFFFFFFF) -> preserved
          (gs vertex-attribute 6 enable) 1
          (gs vertex-attribute 6 binding) 0
          (gs vertex-attribute 6 format) (dx12-value "DXGI_FORMAT_R32G32_FLOAT")
          (gs vertex-attribute 6 offset) #xFFFFFFFF))
  (let ((*dx12-reference-model* nil))
    (let ((orig (symbol-function 'host-dx12-create-graphics-pipeline-state)))
      (unwind-protect
           (progn
             (setf (symbol-function 'host-dx12-create-graphics-pipeline-state)
                   (lambda (dev desc)
                     (declare (ignore dev))
                     (let ((n (dx12-read a "Dx12GraphicsPipelineDesc" desc :num-input-elements))
                           (ep (dx12-read a "Dx12GraphicsPipelineDesc" desc :input-elements)))
                       (setq captured-nelems n
                             captured-elems
                             (loop for idx below n
                                   for e = (dx12-elt "Dx12InputElementDesc" ep idx)
                                   collect (list (dx12-read a "Dx12InputElementDesc" e :semantic-index)
                                                 (dx12-read a "Dx12InputElementDesc" e :aligned-byte-offset)))))
                     1))
             (dx12-emit-graphics-pipeline a 1 2 g 64 64))
        (setf (symbol-function 'host-dx12-create-graphics-pipeline-state) orig))))
  (unless (= captured-nelems 5)
    (error "dx12_pso_fixes: expected 5 sanitized input elements, got ~D (~S)"
           captured-nelems captured-elems))
  (let ((want '((2 0) (3 12) (4 12) (5 13) (6 #xFFFFFFFF))))
    (unless (equal captured-elems want)
      (error "dx12_pso_fixes: sanitized input elements ~S, expected ~S"
             captured-elems want))))

;; ---- 4. NULL PSO bind guard (never call SetPipelineState with 0) ----

(let ((bind-calls nil))
  (let ((*dx12-reference-model* nil))
    (let ((orig (symbol-function 'host-dx12-cmd-set-pipeline-state)))
      (unwind-protect
           (progn
             (setf (symbol-function 'host-dx12-cmd-set-pipeline-state)
                   (lambda (cmd pso)
                     (push (cons cmd pso) bind-calls)
                     nil))
             (dx12-emit-bind-pipeline 100 0)
             (dx12-emit-bind-pipeline 100 42))
        (setf (symbol-function 'host-dx12-cmd-set-pipeline-state) orig))))
  (unless (equal bind-calls '((100 . 42)))
    (error "dx12_pso_fixes: bind-pipeline calls ~S, expected ((100 . 42))" bind-calls)))

;; ---- 5. RTV count trimming (NumRenderTargets vs UNKNOWN RTVFormats, id=925 guard) ----

(dolist (case '((8 () 0)
                (8 ((0 . #x1C)) 1)
                (8 ((1 . #x1C)) 2)))
  (let ((a (make-dx12-arena))
        (g (make-gfx))
        (captured-nrtv -1)
        (raw-count (first case))
        (entries (second case))
        (want-nrtv (third case)))
    (dx12a-init a)
    (let ((gfx g))
      (setf (gs color-target count) raw-count
            (gs primitive topology) (gfx-code topology triangle-list))
      (dolist (e entries)
        (setf (gs color-target (car e) format) (cdr e))))
    (let ((*dx12-reference-model* nil)
          (orig (symbol-function 'host-dx12-create-graphics-pipeline-state)))
      (unwind-protect
           (progn
             (setf (symbol-function 'host-dx12-create-graphics-pipeline-state)
                   (lambda (dev desc)
                     (declare (ignore dev))
                     (setq captured-nrtv (dx12-read a "Dx12GraphicsPipelineDesc" desc :num-render-targets))
                     1))
             (dx12-emit-graphics-pipeline a 1 2 g 64 64))
        (setf (symbol-function 'host-dx12-create-graphics-pipeline-state) orig)))
    (unless (= captured-nrtv want-nrtv)
      (error "dx12_pso_fixes: RTV trim count=~D entries=~S -> ~D, expected ~D"
             raw-count entries captured-nrtv want-nrtv))))

(format t "dx12_pso_fixes: alpha blend sanitization, topology resolution, input layout alignment, RTV trim, and PSO guards ok~%")
