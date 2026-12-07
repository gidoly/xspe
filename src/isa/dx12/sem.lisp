;;;; sem.lisp - Direct3D 12 command semantics on core:gfx.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each command updates the abstract graphics state core:gfx (and dx12-model
;;;; bindings where D3D12 tracks COM objects/root tables) and records its
;;;; :cost class and written state fields for the build-time cost planner.

(in-package :isa.dx12)

;; ---- dynamic rasterizer, viewport, scissor, input-assembler & OM state ----

(defdx12 ("ID3D12GraphicsCommandList" "RSSetViewports") (num-viewports p-viewports)
  "bind NUM-VIEWPORTS viewports starting at slot 0 (D3D12 top-down screen coords)"
  (:cost :dynamic)
  (setf (gs viewport count) num-viewports)
  (dotimes (i num-viewports)
    (let ((vp (dx12-elt "D3D12_VIEWPORT" p-viewports i)))
      (setf (gs viewport i x) (dx12-in "D3D12_VIEWPORT" vp "TopLeftX")
            (gs viewport i y) (dx12-in "D3D12_VIEWPORT" vp "TopLeftY")
            (gs viewport i width) (dx12-in "D3D12_VIEWPORT" vp "Width")
            (gs viewport i height) (dx12-in "D3D12_VIEWPORT" vp "Height")
            (gs viewport i min-depth) (dx12-in "D3D12_VIEWPORT" vp "MinDepth")
            (gs viewport i max-depth) (dx12-in "D3D12_VIEWPORT" vp "MaxDepth")))))

(defdx12 ("ID3D12GraphicsCommandList" "RSSetScissorRects") (num-rects p-rects)
  "bind NUM-RECTS scissor rectangles (right/bottom exclusive -> width/height)"
  (:cost :dynamic)
  (setf (gs scissor count) num-rects)
  (dotimes (i num-rects)
    (let* ((r (dx12-elt "D3D12_RECT" p-rects i))
           (left (dx12-in "D3D12_RECT" r "left"))
           (top (dx12-in "D3D12_RECT" r "top"))
           (right (dx12-in "D3D12_RECT" r "right"))
           (bottom (dx12-in "D3D12_RECT" r "bottom")))
      (setf (gs scissor i x) left
            (gs scissor i y) top
            (gs scissor i width) (max 0 (- right left))
            (gs scissor i height) (max 0 (- bottom top))))))

(defdx12 ("ID3D12GraphicsCommandList" "IASetPrimitiveTopology") (primitive-topology)
  "set dynamic primitive topology (or tessellation patch point count >= 33)"
  (:cost :dynamic)
  (if (>= primitive-topology (dx12-value "D3D_PRIMITIVE_TOPOLOGY_1_CONTROL_POINT_PATCHLIST"))
      (setf (gs primitive patch-points)
            (1+ (- primitive-topology (dx12-value "D3D_PRIMITIVE_TOPOLOGY_1_CONTROL_POINT_PATCHLIST"))))
      (setf (gs primitive topology) (dx12->gfx topology primitive-topology))))

(defdx12 ("ID3D12GraphicsCommandList" "IASetVertexBuffers") (start-slot num-views p-views)
  "bind NUM-VIEWS vertex buffer views (VA, byte size, and byte stride per slot)"
  (:cost :dynamic)
  (when (> num-views 0)
    (setf (gs vertex-binding count) (max (gs vertex-binding count) (+ start-slot num-views))))
  (dotimes (i num-views)
    (let* ((slot (+ start-slot i))
           (v (dx12-elt "D3D12_VERTEX_BUFFER_VIEW" p-views i)))
      (setf (gs vertex-buffer slot address) (dx12-in "D3D12_VERTEX_BUFFER_VIEW" v "BufferLocation")
            (gs vertex-buffer slot offset) 0
            (gs vertex-buffer slot size) (dx12-in "D3D12_VERTEX_BUFFER_VIEW" v "SizeInBytes")
            (gs vertex-binding slot stride) (dx12-in "D3D12_VERTEX_BUFFER_VIEW" v "StrideInBytes")))))

(defdx12 ("ID3D12GraphicsCommandList" "IASetIndexBuffer") (p-view)
  "bind the active index buffer view (or unbind when P-VIEW is 0)"
  (:cost :dynamic)
  (if (= p-view 0)
      (setf (gs index address) 0
            (gs index size) 0
            (gs index offset) 0)
      (setf (gs index address) (dx12-in "D3D12_INDEX_BUFFER_VIEW" p-view "BufferLocation")
            (gs index size) (dx12-in "D3D12_INDEX_BUFFER_VIEW" p-view "SizeInBytes")
            (gs index offset) 0
            (gs index type) (dx12->gfx index-type (dx12-in "D3D12_INDEX_BUFFER_VIEW" p-view "Format")))))

(defdx12 ("ID3D12GraphicsCommandList" "OMSetBlendFactor") (blend-factor)
  "set RGBA blend constant (NULL selects 1, 1, 1, 1 per Direct3D 12 specification)"
  (:cost :dynamic)
  (if (= blend-factor 0)
      (setf (gs blend-constant r) 1.0
            (gs blend-constant g) 1.0
            (gs blend-constant b) 1.0
            (gs blend-constant a) 1.0)
      (setf (gs blend-constant r) (dx12-in "float" (dx12-elt "float" blend-factor 0))
            (gs blend-constant g) (dx12-in "float" (dx12-elt "float" blend-factor 1))
            (gs blend-constant b) (dx12-in "float" (dx12-elt "float" blend-factor 2))
            (gs blend-constant a) (dx12-in "float" (dx12-elt "float" blend-factor 3)))))

(defdx12 ("ID3D12GraphicsCommandList" "OMSetStencilRef") (stencil-ref)
  "set shared front and back stencil reference value"
  (:cost :dynamic)
  (setf (gs stencil-face 0 reference) stencil-ref
        (gs stencil-face 1 reference) stencil-ref))

;; ---- optional dynamic command-list extensions (CommandList1 / 8 / 9) ----

(defdx12 ("ID3D12GraphicsCommandList1" "OMSetDepthBounds") (min max)
  "set dynamic depth bounds range [MIN, MAX] when DepthBoundsTestSupported is active"
  (:cost :commands)
  (setf (gs depth bounds-min) min
        (gs depth bounds-max) max))

(defdx12 ("ID3D12GraphicsCommandList8" "OMSetFrontAndBackStencilRef") (front-stencil-ref back-stencil-ref)
  "set independent front and back stencil reference values (FL12_2+ / CommandList8)"
  (:cost :commands)
  (setf (gs stencil-face 0 reference) front-stencil-ref
        (gs stencil-face 1 reference) back-stencil-ref))

(defdx12 ("ID3D12GraphicsCommandList9" "RSSetDepthBias") (depth-bias depth-bias-clamp slope-scaled-depth-bias)
  "set dynamic depth bias parameters (CommandList9 / DynamicDepthBiasSupported)"
  (:cost :commands)
  (setf (gs depth-bias constant) (float depth-bias 1.0)
        (gs depth-bias clamp) depth-bias-clamp
        (gs depth-bias slope) slope-scaled-depth-bias))

;; ---- render targets & render passes ----

(defdx12 ("ID3D12GraphicsCommandList" "OMSetRenderTargets")
    (num-render-target-descriptors p-render-target-descriptors
     rts-single-handle-to-descriptor-range p-depth-stencil-descriptor)
  "bind output-merger render target view(s) and optional depth-stencil view"
  (:cost :bind)
  (let* ((n (min num-render-target-descriptors 8))
         (base-rtv (if (and (> n 0) (/= p-render-target-descriptors 0))
                       (dx12-in "D3D12_CPU_DESCRIPTOR_HANDLE" p-render-target-descriptors "ptr")
                       0)))
    (setf (dx12-model-rtv-count m) n)
    (dotimes (i 8)
      (let ((h (cond ((>= i n) 0)
                     ((= p-render-target-descriptors 0) 0)
                     ((not (zerop rts-single-handle-to-descriptor-range))
                      (+ base-rtv (* i 8)))
                     (t (dx12-in "D3D12_CPU_DESCRIPTOR_HANDLE"
                                 (dx12-elt "D3D12_CPU_DESCRIPTOR_HANDLE" p-render-target-descriptors i)
                                 "ptr")))))
        (setf (aref (dx12-model-rtvs m) i) h
              (gs attachment i view) h)))
    (let ((dsv (if (= p-depth-stencil-descriptor 0)
                   0
                   (dx12-in "D3D12_CPU_DESCRIPTOR_HANDLE" p-depth-stencil-descriptor "ptr"))))
      (setf (dx12-model-dsv m) dsv
            (gs depth-attachment view) dsv))))

(defdx12 ("ID3D12GraphicsCommandList4" "BeginRenderPass")
    (num-render-targets p-render-targets p-depth-stencil flags)
  "begin a D3D12 render pass binding NUM-RENDER-TARGETS RTVs and optional DSV"
  (:cost :pass)
  (declare (ignore flags))
  (let ((n (min num-render-targets 8)))
    (setf (dx12-model-render-pass-active m) t
          (dx12-model-rtv-count m) n
          (gs pass active) 1)
    (dotimes (i 8)
      (let ((h (if (and (< i n) (/= p-render-targets 0))
                   (dx12-in "D3D12_RENDER_PASS_RENDER_TARGET_DESC"
                            (dx12-elt "D3D12_RENDER_PASS_RENDER_TARGET_DESC" p-render-targets i)
                            "cpuDescriptor.ptr")
                   0)))
        (setf (aref (dx12-model-rtvs m) i) h
              (gs attachment i view) h)))
    (let ((dsv (if (= p-depth-stencil 0)
                   0
                   (dx12-in "D3D12_RENDER_PASS_DEPTH_STENCIL_DESC" p-depth-stencil "cpuDescriptor.ptr"))))
      (setf (dx12-model-dsv m) dsv
            (gs depth-attachment view) dsv))))

(defdx12 ("ID3D12GraphicsCommandList4" "EndRenderPass") ()
  "end the active D3D12 render pass"
  (:cost :pass)
  (setf (dx12-model-render-pass-active m) nil
        (gs pass active) 0))

;; ---- root signature & descriptor table / root argument bindings ----

(defdx12 ("ID3D12GraphicsCommandList" "SetDescriptorHeaps") (num-descriptor-heaps pp-descriptor-heaps)
  "bind descriptor heaps (CBV/SRV/UAV and/or SAMPLER) for subsequent descriptor tables"
  (:cost :bind)
  (dotimes (i (min num-descriptor-heaps 4))
    (setf (aref (dx12-model-desc-heaps m) i)
          (dx12-in "uint64_t" (dx12-elt "uint64_t" pp-descriptor-heaps i)))))

(defdx12 ("ID3D12GraphicsCommandList" "SetGraphicsRootDescriptorTable") (root-parameter-index base-descriptor)
  "bind a GPU descriptor table handle at ROOT-PARAMETER-INDEX for graphics shaders"
  (:cost :bind)
  (when (< root-parameter-index 21)
    (setf (gs descriptor root-parameter-index bound) 1
          (gs descriptor root-parameter-index view) base-descriptor)))

(defdx12 ("ID3D12GraphicsCommandList" "SetGraphicsRoot32BitConstants")
    (root-parameter-index num-32bit-values-to-set p-src-data dest-offset-in-32bit-values)
  "set root 32-bit inline constants for graphics shaders"
  (:cost :bind)
  (when (< root-parameter-index 90)
    (setf (gs constant-buffer root-parameter-index address) p-src-data
          (gs constant-buffer root-parameter-index size) (* num-32bit-values-to-set 4)
          (gs constant-buffer root-parameter-index offset) (* dest-offset-in-32bit-values 4))))

(defdx12 ("ID3D12GraphicsCommandList" "SetGraphicsRootConstantBufferView")
    (root-parameter-index buffer-location)
  "bind a root CBV GPU virtual address for graphics shaders"
  (:cost :bind)
  (when (< root-parameter-index 90)
    (setf (gs constant-buffer root-parameter-index address) buffer-location
          (gs constant-buffer root-parameter-index buffer) buffer-location
          (gs constant-buffer root-parameter-index offset) 0)))

(defdx12 ("ID3D12GraphicsCommandList" "SetGraphicsRootShaderResourceView")
    (root-parameter-index buffer-location)
  "bind a root SRV GPU virtual address for graphics shaders"
  (:cost :bind)
  (when (< root-parameter-index 21)
    (setf (gs descriptor root-parameter-index bound) 1
          (gs descriptor root-parameter-index view) buffer-location)))

;; ---- clears, draws & compute dispatch ----

(defdx12 ("ID3D12GraphicsCommandList" "ClearRenderTargetView")
    (render-target-view color-rgba num-rects p-rects)
  "clear RENDER-TARGET-VIEW to COLOR-RGBA[0..3] over P-RECTS[0] or active area"
  (:cost :draw)
  (let ((att 0)
        (r (dx12-in "float" (dx12-elt "float" color-rgba 0)))
        (g (dx12-in "float" (dx12-elt "float" color-rgba 1)))
        (b (dx12-in "float" (dx12-elt "float" color-rgba 2)))
        (a (dx12-in "float" (dx12-elt "float" color-rgba 3)))
        (x (gs pass x))
        (y (gs pass y))
        (w (gs pass width))
        (h (gs pass height)))
    (dotimes (i (dx12-model-rtv-count m))
      (when (= (aref (dx12-model-rtvs m) i) render-target-view)
        (setq att i)))
    (when (and (> num-rects 0) (/= p-rects 0))
      (let ((left (dx12-in "D3D12_RECT" p-rects "left"))
            (top (dx12-in "D3D12_RECT" p-rects "top"))
            (right (dx12-in "D3D12_RECT" p-rects "right"))
            (bottom (dx12-in "D3D12_RECT" p-rects "bottom")))
        (setq x left y top w (max 0 (- right left)) h (max 0 (- bottom top)))))
    (gfx-clear gfx 1 att r g b a 0.0 0 x y w h)))

(defdx12 ("ID3D12GraphicsCommandList" "ClearDepthStencilView")
    (depth-stencil-view clear-flags depth stencil num-rects p-rects)
  "clear DEPTH-STENCIL-VIEW depth (flag #x1) and/or stencil (flag #x2)"
  (:cost :draw)
  (:inputs (aspects 2 4 6))
  (declare (ignore depth-stencil-view))
  (let ((aspects (logior (if (logtest clear-flags (dx12-value "D3D12_CLEAR_FLAG_DEPTH")) 2 0)
                         (if (logtest clear-flags (dx12-value "D3D12_CLEAR_FLAG_STENCIL")) 4 0)))
        (x (gs pass x))
        (y (gs pass y))
        (w (gs pass width))
        (h (gs pass height)))
    (when (and (> num-rects 0) (/= p-rects 0))
      (let ((left (dx12-in "D3D12_RECT" p-rects "left"))
            (top (dx12-in "D3D12_RECT" p-rects "top"))
            (right (dx12-in "D3D12_RECT" p-rects "right"))
            (bottom (dx12-in "D3D12_RECT" p-rects "bottom")))
        (setq x left y top w (max 0 (- right left)) h (max 0 (- bottom top)))))
    (gfx-clear gfx aspects 0 0.0 0.0 0.0 0.0 depth stencil x y w h)))

(defdx12 ("ID3D12GraphicsCommandList" "DrawInstanced")
    (vertex-count-per-instance instance-count start-vertex-location start-instance-location)
  "non-indexed instanced draw"
  (:cost :draw)
  (gfx-draw gfx (gfx-code draw-kind direct)
            vertex-count-per-instance instance-count
            start-vertex-location 0 start-instance-location))

(defdx12 ("ID3D12GraphicsCommandList" "DrawIndexedInstanced")
    (index-count-per-instance instance-count start-index-location base-vertex-location start-instance-location)
  "indexed instanced draw"
  (:cost :draw)
  (gfx-draw gfx (gfx-code draw-kind indexed)
            index-count-per-instance instance-count
            start-index-location base-vertex-location start-instance-location))

(defdx12 ("ID3D12GraphicsCommandList" "ExecuteIndirect")
    (p-command-signature max-command-count p-argument-buffer argument-buffer-offset
     p-count-buffer count-buffer-offset)
  "indirect draw/dispatch through a command signature and GPU argument buffer"
  (:cost :draw)
  (declare (ignore p-command-signature p-count-buffer count-buffer-offset))
  (gfx-draw-indirect gfx (gfx-code draw-kind indirect)
                     p-argument-buffer argument-buffer-offset max-command-count 0))

(defdx12 ("ID3D12GraphicsCommandList" "Dispatch")
    (thread-group-count-x thread-group-count-y thread-group-count-z)
  "dispatch compute thread groups"
  (:cost :draw)
  (declare (ignore thread-group-count-x thread-group-count-y thread-group-count-z))
  (setf (gs draw serial) (wrap 32 (+ (gs draw serial) 1))))
