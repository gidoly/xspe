;;;; sem.lisp - verify Direct3D 12 semantics on core:gfx, PSO baking, arena & enum maps.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.dx12)

;; 1. Verify all defdx12 commands carry :cost metadata
(let ((cmds (dx12-sem-cmds)))
  (assert (>= (length cmds) 20))
  (format t "sem-cmds: ~D~%" (length cmds))
  (dolist (c cmds)
    (let ((sem (dx12c-sem c)))
      (assert (getf sem :cost))
      (assert (getf sem :fn)))))

;; 2. Verify canonical <-> DX12 enum round-trips
(dolist (pair '((topology triangle-list) (topology point-list) (topology line-strip)
                (polygon-mode fill) (polygon-mode line)
                (cull-mode none) (cull-mode front) (cull-mode back)
                (front-face counter-clockwise) (front-face clockwise)
                (compare-op less) (compare-op greater-or-equal) (compare-op always)
                (stencil-op keep) (stencil-op replace) (stencil-op increment-and-wrap)
                (blend-factor src-alpha) (blend-factor one-minus-src-alpha)
                (blend-factor constant-alpha) (blend-factor one-minus-constant-alpha)
                (blend-op add) (blend-op reverse-subtract) (blend-op max)
                (logic-op copy) (logic-op equivalent) (logic-op xor) (logic-op invert)
                (index-type uint16) (index-type uint32) (index-type uint8)
                (input-rate vertex) (input-rate instance)
                (address-mode repeat) (address-mode mirrored-repeat)
                (address-mode clamp-to-edge) (address-mode clamp-to-border)
                (address-mode mirror-clamp-to-edge)))
  (let* ((kind (first pair))
         (sym (intern (symbol-name (second pair)) :core))
         (code (eval `(gfx-code ,kind ,sym)))
         (dval (eval `(gfx->dx12 ,kind ,code)))
         (back (eval `(dx12->gfx ,kind ,dval))))
    (assert (= back code))))

;; 3. Exercise arena reads/writes and exhaustion check
(let* ((m (make-dx12-model))
       (a (dx12-model-arena m))
       (g (dx12-model-gfx m)))
  (assert (= (dx12a-alloc a (1+ (dx12-arena-capacity)) 4) 0))
  (assert (= (dx12a-overflow a) 1))
  (dx12a-reset a)
  (assert (= (dx12a-overflow a) 0))

  ;; RSSetViewports
  (let ((vp (dx12-alloc a "D3D12_VIEWPORT" 2)))
    (dx12-set a "D3D12_VIEWPORT" (dx12-elt "D3D12_VIEWPORT" vp 0)
              :top-left-x 10.0 :top-left-y 20.0 :width 800.0 :height 600.0 :min-depth 0.0 :max-depth 1.0)
    (dx12-set a "D3D12_VIEWPORT" (dx12-elt "D3D12_VIEWPORT" vp 1)
              :top-left-x 0.0 :top-left-y 0.0 :width 400.0 :height 300.0 :min-depth 0.25 :max-depth 0.75)
    (dx12/rs-set-viewports m 2 vp)
    (assert (= (gfx-viewport-count g) 2))
    (format t "vp0: ~A ~A ~A ~A ~A ~A~%"
            (gfx-ref g viewport 0 x) (gfx-ref g viewport 0 y)
            (gfx-ref g viewport 0 width) (gfx-ref g viewport 0 height)
            (gfx-ref g viewport 0 min-depth) (gfx-ref g viewport 0 max-depth))
    (format t "vp1: ~A ~A~%" (gfx-ref g viewport 1 min-depth) (gfx-ref g viewport 1 max-depth)))

  ;; RSSetScissorRects
  (let ((rc (dx12-alloc a "D3D12_RECT")))
    (dx12-set a "D3D12_RECT" rc :left 12 :top 24 :right 412 :bottom 324)
    (dx12/rs-set-scissor-rects m 1 rc)
    (format t "sc0: ~D ~D ~D ~D~%"
            (gfx-ref g scissor 0 x) (gfx-ref g scissor 0 y)
            (gfx-ref g scissor 0 width) (gfx-ref g scissor 0 height)))

  ;; IASetPrimitiveTopology (normal and patch-list)
  (dx12/ia-set-primitive-topology m (dx12-value "D3D_PRIMITIVE_TOPOLOGY_TRIANGLESTRIP"))
  (assert (= (gfx-primitive-topology g) (gfx-code topology triangle-strip)))
  (dx12/ia-set-primitive-topology m (+ (dx12-value "D3D_PRIMITIVE_TOPOLOGY_1_CONTROL_POINT_PATCHLIST") 2))
  (assert (= (gfx-primitive-patch-points g) 3))

  ;; IASetVertexBuffers & IASetIndexBuffer
  (let ((vb (dx12-alloc a "D3D12_VERTEX_BUFFER_VIEW"))
        (ib (dx12-alloc a "D3D12_INDEX_BUFFER_VIEW")))
    (dx12-set a "D3D12_VERTEX_BUFFER_VIEW" vb :buffer-location #x400000 :size-in-bytes 1024 :stride-in-bytes 32)
    (dx12/ia-set-vertex-buffers m 1 1 vb)
    (format t "vb1: #x~X ~D ~D count=~D~%"
            (gfx-ref g vertex-buffer 1 address) (gfx-ref g vertex-buffer 1 size)
            (gfx-ref g vertex-binding 1 stride) (gfx-vertex-binding-count g))
    (dx12-set a "D3D12_INDEX_BUFFER_VIEW" ib :buffer-location #x500000 :size-in-bytes 256
              :format (dx12-value "DXGI_FORMAT_R32_UINT"))
    (dx12/ia-set-index-buffer m ib)
    (format t "ib: #x~X ~D type=~D~%" (gfx-index-address g) (gfx-index-size g) (gfx-index-type g))
    (dx12/ia-set-index-buffer m 0)
    (assert (= (gfx-index-address g) 0)))

  ;; OMSetBlendFactor (NULL -> 1,1,1,1) & pointer
  (dx12/om-set-blend-factor m 0)
  (assert (= (gfx-blend-constant-r g) 1.0))
  (let ((bf (dx12-alloc a "float" 4)))
    (dx12a-put32 a (+ (dx12a-off a bf) 0) (f32-bits 0.25))
    (dx12a-put32 a (+ (dx12a-off a bf) 4) (f32-bits 0.50))
    (dx12a-put32 a (+ (dx12a-off a bf) 8) (f32-bits 0.75))
    (dx12a-put32 a (+ (dx12a-off a bf) 12) (f32-bits 1.0))
    (dx12/om-set-blend-factor m bf)
    (format t "bf: ~A ~A ~A ~A~%"
            (gfx-blend-constant-r g) (gfx-blend-constant-g g)
            (gfx-blend-constant-b g) (gfx-blend-constant-a g)))

  ;; Stencil ref, depth bounds, depth bias
  (dx12/om-set-stencil-ref m #x5A)
  (assert (= (gfx-ref g stencil-face 0 reference) #x5A))
  (assert (= (gfx-ref g stencil-face 1 reference) #x5A))
  (dx12/om-set-front-and-back-stencil-ref m #x11 #x22)
  (format t "stencil-ref: ~X ~X~%" (gfx-ref g stencil-face 0 reference) (gfx-ref g stencil-face 1 reference))
  (dx12/om-set-depth-bounds m 0.1 0.9)
  (format t "depth-bounds: ~A ~A~%" (gfx-depth-bounds-min g) (gfx-depth-bounds-max g))
  (dx12/rs-set-depth-bias m -2.0 0.5 1.25)
  (format t "depth-bias: ~A ~A ~A~%"
          (gfx-depth-bias-constant g) (gfx-depth-bias-clamp g) (gfx-depth-bias-slope g))

  ;; OMSetRenderTargets & Clear & Begin/EndRenderPass
  (let ((rtvs (dx12-alloc a "D3D12_CPU_DESCRIPTOR_HANDLE" 2))
        (dsv (dx12-alloc a "D3D12_CPU_DESCRIPTOR_HANDLE"))
        (rgba (dx12-alloc a "float" 4)))
    (dx12-set a "D3D12_CPU_DESCRIPTOR_HANDLE" (dx12-elt "D3D12_CPU_DESCRIPTOR_HANDLE" rtvs 0) :ptr #x1000)
    (dx12-set a "D3D12_CPU_DESCRIPTOR_HANDLE" (dx12-elt "D3D12_CPU_DESCRIPTOR_HANDLE" rtvs 1) :ptr #x1020)
    (dx12-set a "D3D12_CPU_DESCRIPTOR_HANDLE" dsv :ptr #x2000)
    (dx12/om-set-render-targets m 2 rtvs 0 dsv)
    (format t "rtvs: #x~X #x~X dsv=#x~X~%"
            (gfx-ref g attachment 0 view) (gfx-ref g attachment 1 view) (gfx-depth-attachment-view g))
    (dx12a-put32 a (+ (dx12a-off a rgba) 0) (f32-bits 0.25))
    (dx12a-put32 a (+ (dx12a-off a rgba) 12) (f32-bits 1.0))
    (dx12/clear-render-target-view m #x1020 rgba 0 0)
    (format t "clear-rtv: att=~D aspects=~D r=~A a=~A~%"
            (gfx-clear-attachment g) (gfx-clear-aspects g) (gfx-clear-r g) (gfx-clear-a g))
    (dx12/clear-depth-stencil-view m #x2000 3 0.5 #x33 0 0)
    (format t "clear-dsv: aspects=~D depth=~A stencil=#x~X~%"
            (gfx-clear-aspects g) (gfx-clear-depth g) (gfx-clear-stencil g)))

  ;; Draw & Dispatch
  (dx12/draw-instanced m 3 2 1 4)
  (format t "draw: kind=~D count=~D inst=~D first=~D first-inst=~D~%"
          (gfx-draw-kind g) (gfx-draw-count g) (gfx-draw-instances g)
          (gfx-draw-first g) (gfx-draw-first-instance g))
  (dx12/draw-indexed-instanced m 6 1 2 -1 0)
  (format t "draw-idx: kind=~D count=~D first=~D voff=~D~%"
          (gfx-draw-kind g) (gfx-draw-count g) (gfx-draw-first g) (gfx-draw-vertex-offset g))
  (dx12/execute-indirect m 1 4 #x700000 64 0 0)
  (format t "draw-ind: kind=~D buf=#x~X off=~D cnt=~D~%"
          (gfx-draw-kind g) (gfx-draw-buffer g) (gfx-draw-offset g) (gfx-draw-draw-count g))

  ;; Root signature + PSO bake & SetPipelineState restore
  (let* ((rs (dx12/create-root-signature m 0 0 0 0 0))
         (elems (dx12-alloc a "Dx12InputElementDesc" 1))
         (pso-desc (dx12-alloc a "Dx12GraphicsPipelineDesc")))
    (dx12-set a "Dx12InputElementDesc" elems
              :semantic-index 0
              :format (dx12-value "DXGI_FORMAT_R32G32B32_FLOAT")
              :input-slot 0 :aligned-byte-offset 0
              :input-slot-class (dx12-value "D3D12_INPUT_CLASSIFICATION_PER_VERTEX_DATA")
              :instance-data-step-rate 0)
    (dx12-set a "Dx12GraphicsPipelineDesc" pso-desc
              :root-signature rs
              :vs-bytecode #xAA01 :vs-size 128
              :ps-bytecode #xBB02 :ps-size 64
              :input-elements elems :num-input-elements 1
              :primitive-topology-type (dx12-value "D3D12_PRIMITIVE_TOPOLOGY_TYPE_TRIANGLE")
              :fill-mode (dx12-value "D3D12_FILL_MODE_SOLID")
              :cull-mode (dx12-value "D3D12_CULL_MODE_BACK")
              :front-ccw 1 :depth-clip-disable 0
              :depth-bias -2 :depth-bias-clamp 0.5 :slope-scaled-depth-bias 1.25
              :depth-enable 1 :depth-write 1 :depth-func (dx12-value "D3D12_COMPARISON_FUNC_LESS_EQUAL")
              :stencil-enable 1 :stencil-read-mask #xF0 :stencil-write-mask #x0F
              "front_face.stencil_fail_op" (dx12-value "D3D12_STENCIL_OP_KEEP")
              "front_face.stencil_depth_fail_op" (dx12-value "D3D12_STENCIL_OP_INCR_SAT")
              "front_face.stencil_pass_op" (dx12-value "D3D12_STENCIL_OP_REPLACE")
              "front_face.stencil_func" (dx12-value "D3D12_COMPARISON_FUNC_EQUAL")
              "back_face.stencil_fail_op" (dx12-value "D3D12_STENCIL_OP_ZERO")
              "back_face.stencil_depth_fail_op" (dx12-value "D3D12_STENCIL_OP_DECR")
              "back_face.stencil_pass_op" (dx12-value "D3D12_STENCIL_OP_INVERT")
              "back_face.stencil_func" (dx12-value "D3D12_COMPARISON_FUNC_NOT_EQUAL")
              :alpha-to-coverage 0 :independent-blend 0 :sample-mask #xFFFFFFFF
              :num-render-targets 2 :dsv-format (dx12-value "DXGI_FORMAT_D24_UNORM_S8_UINT") :sample-count 1)
    (dx12-set a "Dx12GraphicsPipelineDesc" pso-desc
              "rt_blend[0].blend_enable" 1
              "rt_blend[0].src_blend" (dx12-value "D3D12_BLEND_SRC_ALPHA")
              "rt_blend[0].dest_blend" (dx12-value "D3D12_BLEND_INV_SRC_ALPHA")
              "rt_blend[0].blend_op" (dx12-value "D3D12_BLEND_OP_ADD")
              "rt_blend[0].write_mask" #x7
              "rtv_formats[0]" (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")
              "rtv_formats[1]" (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM"))
    (let ((pso (dx12/create-graphics-pipeline-state m pso-desc 0 0)))
      ;; Mutate live state then confirm SetPipelineState restores PSO-owned state.
      (let ((gfx g))
        (setf (gs raster cull-mode) (gfx-code cull-mode none)
              (gs depth test) 0
              (gs depth-bias enable) 0
              (gs depth-bias constant) 0.0
              (gs stencil test) 0
              (gs stencil-face 0 pass-op) (gfx-code stencil-op keep)
              (gs stencil-face 0 write-mask) #xFF
              (gs stencil-face 1 compare) (gfx-code compare-op always)))
      (dx12/set-pipeline-state m pso)
      (dx12/set-graphics-root-signature m rs)
      (assert (= (gfx-depth-bias-enable g) 1))
      (assert (= (gfx-depth-bias-constant g) -2.0))
      (assert (= (gfx-depth-bias-clamp g) 0.5))
      (assert (= (gfx-depth-bias-slope g) 1.25))
      (assert (= (gfx-stencil-test g) 1))
      (assert (= (gfx-ref g stencil-face 0 fail-op) (gfx-code stencil-op keep)))
      (assert (= (gfx-ref g stencil-face 0 depth-fail-op) (gfx-code stencil-op increment-and-clamp)))
      (assert (= (gfx-ref g stencil-face 0 pass-op) (gfx-code stencil-op replace)))
      (assert (= (gfx-ref g stencil-face 0 compare) (gfx-code compare-op equal)))
      (assert (= (gfx-ref g stencil-face 0 compare-mask) #xF0))
      (assert (= (gfx-ref g stencil-face 0 write-mask) #x0F))
      (assert (= (gfx-ref g stencil-face 1 fail-op) (gfx-code stencil-op zero)))
      (assert (= (gfx-ref g stencil-face 1 depth-fail-op) (gfx-code stencil-op decrement-and-wrap)))
      (assert (= (gfx-ref g stencil-face 1 pass-op) (gfx-code stencil-op invert)))
      (assert (= (gfx-ref g stencil-face 1 compare) (gfx-code compare-op not-equal)))
      (format t "pso: handle=~D vs=#x~X ps=#x~X cull=~D ff=~D db=~D/~A/~A/~A depth=~D/~D/~D st=~D/#x~X/#x~X f=~D/~D b=~D/~D rtv0=~D b0=~D/~D b1=~D~%"
              (gfx-pipeline-handle g)
              (gfx-ref g program 0 identity) (gfx-ref g program 1 identity)
              (gfx-raster-cull-mode g) (gfx-raster-front-face g)
              (gfx-depth-bias-enable g) (gfx-depth-bias-constant g) (gfx-depth-bias-clamp g) (gfx-depth-bias-slope g)
              (gfx-depth-test g) (gfx-depth-write g) (gfx-depth-compare g)
              (gfx-stencil-test g) (gfx-ref g stencil-face 0 compare-mask) (gfx-ref g stencil-face 0 write-mask)
              (gfx-ref g stencil-face 0 pass-op) (gfx-ref g stencil-face 0 compare)
              (gfx-ref g stencil-face 1 pass-op) (gfx-ref g stencil-face 1 compare)
              (gfx-ref g color-target 0 format)
              (gfx-ref g blend 0 enable) (gfx-ref g blend 0 write-mask)
              (gfx-ref g blend 1 enable)))))
