;;;; emit.lisp - static Lisp emitters from core:gfx into Direct3D 12 host_dx12_* calls.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Everything here is static Lisp compilable by ctil to C99 (ctil --emit).
;;;; Descriptors are allocated in dx12-arena using C99 layouts from
;;;; layout.lisp matching tools/ctil/resolute/dx12/dx12.h 1:1.

(in-package :isa.dx12)

;; ---- dynamic command-list emitters ----

(defun dx12-emit-viewport (a cmd x y width height znear zfar)
  (let ((vp (dx12-alloc a "Dx12Viewport")))
    (dx12-set a "Dx12Viewport" vp
              :top-left-x x :top-left-y y
              :width width :height height
              :min-depth znear :max-depth zfar)
    (host-dx12-cmd-rs-set-viewports cmd 1 vp)))

(defun dx12-emit-viewports (a cmd g)
  (let* ((n (max 1 (min (gfx-viewport-count g) 16)))
         (arr (dx12-alloc a "Dx12Viewport" n)))
    (dotimes (i n)
      (dx12-set a "Dx12Viewport" (dx12-elt "Dx12Viewport" arr i)
                :top-left-x (gfx-ref g viewport i x)
                :top-left-y (gfx-ref g viewport i y)
                :width (gfx-ref g viewport i width)
                :height (gfx-ref g viewport i height)
                :min-depth (gfx-ref g viewport i min-depth)
                :max-depth (gfx-ref g viewport i max-depth)))
    (host-dx12-cmd-rs-set-viewports cmd n arr)))

(defun dx12-emit-scissor (a cmd x y width height)
  (let ((r (dx12-alloc a "Dx12Rect")))
    (dx12-set a "Dx12Rect" r
              :left x :top y
              :right (+ x width) :bottom (+ y height))
    (host-dx12-cmd-rs-set-scissor-rects cmd 1 r)))

(defun dx12-emit-scissors (a cmd g)
  (let* ((n (max 1 (min (gfx-scissor-count g) 16)))
         (arr (dx12-alloc a "Dx12Rect" n)))
    (dotimes (i n)
      (let ((x (gfx-ref g scissor i x))
            (y (gfx-ref g scissor i y)))
        (dx12-set a "Dx12Rect" (dx12-elt "Dx12Rect" arr i)
                  :left x :top y
                  :right (+ x (gfx-ref g scissor i width))
                  :bottom (+ y (gfx-ref g scissor i height)))))
    (host-dx12-cmd-rs-set-scissor-rects cmd n arr)))

(defun dx12-resolve-topology (topology &optional (patch-points 0))
  "Map core:gfx topology code to a valid non-UNDEFINED D3D_PRIMITIVE_TOPOLOGY."
  (cond
    ((= topology (gfx-code topology point-list))
     (dx12-value "D3D_PRIMITIVE_TOPOLOGY_POINTLIST"))
    ((= topology (gfx-code topology line-list))
     (dx12-value "D3D_PRIMITIVE_TOPOLOGY_LINELIST"))
    ((or (= topology (gfx-code topology line-strip))
         (= topology (gfx-code topology line-loop)))
     (dx12-value "D3D_PRIMITIVE_TOPOLOGY_LINESTRIP"))
    ((= topology (gfx-code topology line-list-with-adjacency))
     (dx12-value "D3D_PRIMITIVE_TOPOLOGY_LINELIST_ADJ"))
    ((= topology (gfx-code topology line-strip-with-adjacency))
     (dx12-value "D3D_PRIMITIVE_TOPOLOGY_LINESTRIP_ADJ"))
    ((= topology (gfx-code topology triangle-strip))
     (dx12-value "D3D_PRIMITIVE_TOPOLOGY_TRIANGLESTRIP"))
    ((= topology (gfx-code topology triangle-list-with-adjacency))
     (dx12-value "D3D_PRIMITIVE_TOPOLOGY_TRIANGLELIST_ADJ"))
    ((= topology (gfx-code topology triangle-strip-with-adjacency))
     (dx12-value "D3D_PRIMITIVE_TOPOLOGY_TRIANGLESTRIP_ADJ"))
    ((and (= topology (gfx-code topology patch-list)) (>= patch-points 1) (<= patch-points 32))
     (+ 32 patch-points))
    (t (dx12-value "D3D_PRIMITIVE_TOPOLOGY_TRIANGLELIST"))))

(defun dx12-resolve-topology-type (topology)
  "Map core:gfx topology code to a valid non-UNDEFINED D3D12_PRIMITIVE_TOPOLOGY_TYPE
   matching DX12-RESOLVE-TOPOLOGY."
  (cond
    ((= topology (gfx-code topology point-list))
     (dx12-value "D3D12_PRIMITIVE_TOPOLOGY_TYPE_POINT"))
    ((or (= topology (gfx-code topology line-list))
         (= topology (gfx-code topology line-strip))
         (= topology (gfx-code topology line-loop))
         (= topology (gfx-code topology line-list-with-adjacency))
         (= topology (gfx-code topology line-strip-with-adjacency)))
     (dx12-value "D3D12_PRIMITIVE_TOPOLOGY_TYPE_LINE"))
    ((= topology (gfx-code topology patch-list))
     (dx12-value "D3D12_PRIMITIVE_TOPOLOGY_TYPE_PATCH"))
    (t (dx12-value "D3D12_PRIMITIVE_TOPOLOGY_TYPE_TRIANGLE"))))

(defun dx12-alpha-blend-factor (factor default)
  "Map core:gfx blend-factor FACTOR to a D3D12_BLEND valid for SrcBlendAlpha/DestBlendAlpha.
   D3D12 forbids color-manipulating factors (*_COLOR) in alpha blend slots; map them to
   their *_ALPHA equivalents."
  (let ((b (gfx->dx12 blend-factor factor default)))
    (cond
      ((= b (dx12-value "D3D12_BLEND_SRC_COLOR"))      (dx12-value "D3D12_BLEND_SRC_ALPHA"))
      ((= b (dx12-value "D3D12_BLEND_INV_SRC_COLOR"))  (dx12-value "D3D12_BLEND_INV_SRC_ALPHA"))
      ((= b (dx12-value "D3D12_BLEND_DEST_COLOR"))     (dx12-value "D3D12_BLEND_DEST_ALPHA"))
      ((= b (dx12-value "D3D12_BLEND_INV_DEST_COLOR")) (dx12-value "D3D12_BLEND_INV_DEST_ALPHA"))
      ((= b (dx12-value "D3D12_BLEND_SRC1_COLOR"))     (dx12-value "D3D12_BLEND_SRC1_ALPHA"))
      ((= b (dx12-value "D3D12_BLEND_INV_SRC1_COLOR")) (dx12-value "D3D12_BLEND_INV_SRC1_ALPHA"))
      (t b))))

(defun dx12-emit-topology (cmd topology &optional (patch-points 0))
  (host-dx12-cmd-ia-set-primitive-topology cmd (dx12-resolve-topology topology patch-points)))

(defun dx12-emit-blend-factor (a cmd r g b alpha)
  (let ((p (dx12-alloc a "float" 4)))
    (dx12a-put32 a (+ (dx12a-off a p) 0) (f32-bits r))
    (dx12a-put32 a (+ (dx12a-off a p) 4) (f32-bits g))
    (dx12a-put32 a (+ (dx12a-off a p) 8) (f32-bits b))
    (dx12a-put32 a (+ (dx12a-off a p) 12) (f32-bits alpha))
    (host-dx12-cmd-om-set-blend-factor cmd p)))

(defun dx12-resolve-strip-cut (g)
  "Map core:gfx primitive-restart / restart-index / index-type to D3D12_INDEX_BUFFER_STRIP_CUT_VALUE (0..2)."
  (declare (type core:gfx g))
  (cond ((zerop (gfx-primitive-restart g)) 0)
        ((= (gfx-primitive-restart-index g) #xFFFF) 1)
        ((= (gfx-index-type g) (gfx-code index-type uint32)) 2)
        ((= (gfx-primitive-restart-index g) #xFFFFFFFF) 2)
        (t 1)))

(defun dx12-emit-stencil-ref (cmd stencil-ref)
  (host-dx12-cmd-om-set-stencil-ref cmd stencil-ref))

(defun dx12-emit-front-and-back-stencil-ref (cmd front-ref back-ref)
  (host-dx12-cmd-om-set-front-and-back-stencil-ref cmd front-ref back-ref))

(defun dx12-emit-depth-bounds (cmd depth-min depth-max)
  (host-dx12-cmd-om-set-depth-bounds cmd depth-min depth-max))

(defun dx12-emit-depth-bias (cmd depth-bias depth-bias-clamp slope-scaled-depth-bias)
  (host-dx12-cmd-rs-set-depth-bias cmd depth-bias depth-bias-clamp slope-scaled-depth-bias))

(defun dx12-emit-index-buffer-strip-cut-value (cmd strip-cut-value)
  (host-dx12-cmd-ia-set-index-buffer-strip-cut-value cmd strip-cut-value))

(defun dx12-emit-set-predication (cmd buffer aligned-buffer-offset operation)
  (host-dx12-cmd-set-predication cmd buffer aligned-buffer-offset operation))

(defun dx12-emit-vertex-buffer (a cmd slot addr size stride)
  (let ((v (dx12-alloc a "Dx12VertexBufferView")))
    (dx12-set a "Dx12VertexBufferView" v
              :buffer-location addr
              :size-in-bytes size
              :stride-in-bytes stride)
    (host-dx12-cmd-ia-set-vertex-buffers cmd slot 1 v)))

(defun dx12-emit-vertex-buffers (a cmd g)
  (let ((n (gfx-vertex-binding-count g)))
    (when (> n 0)
      (let* ((count (min n 16))
             (arr (dx12-alloc a "Dx12VertexBufferView" count)))
        (dotimes (i count)
          (let* ((addr (gfx-ref g vertex-buffer i address))
                 (loc (if (zerop addr)
                          (+ (gfx-ref g vertex-buffer i buffer) (gfx-ref g vertex-buffer i offset))
                          addr)))
            (dx12-set a "Dx12VertexBufferView" (dx12-elt "Dx12VertexBufferView" arr i)
                      :buffer-location loc
                      :size-in-bytes (ldb (byte 32 0) (gfx-ref g vertex-buffer i size))
                      :stride-in-bytes (gfx-ref g vertex-binding i stride))))
        (host-dx12-cmd-ia-set-vertex-buffers cmd 0 count arr)))))

(defun dx12-emit-index-buffer (a cmd addr size index-type)
  (let ((v (dx12-alloc a "Dx12IndexBufferView")))
    (dx12-set a "Dx12IndexBufferView" v
              :buffer-location addr
              :size-in-bytes size
              :format (gfx->dx12 index-type index-type))
    (host-dx12-cmd-ia-set-index-buffer cmd v)))

(defun dx12-emit-bind-pipeline (cmd pso)
  (when (/= pso 0)
    (host-dx12-cmd-set-pipeline-state cmd pso)))

(defun dx12-emit-bind-root-signature (cmd root-sig)
  (host-dx12-cmd-set-graphics-root-signature cmd root-sig))

(defun dx12-emit-render-targets (a cmd g)
  (let* ((n (min (gfx-color-target-count g) 8))
         (rtv-arr (if (> n 0) (dx12-alloc a "uint64_t" n) 0))
         (dsv-val (gfx-depth-attachment-view g))
         (dsv-ptr (if (zerop dsv-val) 0 (dx12-alloc a "uint64_t"))))
    (dotimes (i n)
      (dx12a-put64 a (dx12a-off a (dx12-elt "uint64_t" rtv-arr i))
                   (gfx-ref g attachment i view)))
    (when (/= dsv-ptr 0)
      (dx12a-put64 a (dx12a-off a dsv-ptr) dsv-val))
    (host-dx12-cmd-om-set-render-targets cmd n rtv-arr 0 dsv-ptr)))

(defun dx12-emit-begin-render-pass (a cmd g begin-access end-access
                                    clear-r clear-g clear-b clear-a
                                    depth-begin-access depth-end-access
                                    clear-depth clear-stencil flags)
  (let* ((n (min (gfx-color-target-count g) 8))
         (rt-arr (if (> n 0) (dx12-alloc a "Dx12RenderPassRtDesc" n) 0))
         (dsv-val (gfx-depth-attachment-view g))
         (ds-ptr (if (zerop dsv-val) 0 (dx12-alloc a "Dx12RenderPassDsDesc"))))
    (dotimes (i n)
      (let* ((rt (dx12-elt "Dx12RenderPassRtDesc" rt-arr i))
             (cv (+ rt (dx12-offsetof "Dx12RenderPassRtDesc" "clear_value")))
             (col (+ cv (dx12-offsetof "Dx12ClearValue" "color"))))
        (dx12-set a "Dx12RenderPassRtDesc" rt
                  :cpu-descriptor (gfx-ref g attachment i view)
                  :begin-access begin-access
                  :end-access end-access)
        (dx12-set a "Dx12ClearValue" cv
                  :format (let ((f (gfx-ref g color-target i format)))
                            (if (zerop f) (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM") f))
                  :is-depth 0)
        (dx12a-put32 a (+ (dx12a-off a col) 0) (f32-bits clear-r))
        (dx12a-put32 a (+ (dx12a-off a col) 4) (f32-bits clear-g))
        (dx12a-put32 a (+ (dx12a-off a col) 8) (f32-bits clear-b))
        (dx12a-put32 a (+ (dx12a-off a col) 12) (f32-bits clear-a))))
    (when (/= ds-ptr 0)
      (let* ((dcv (+ ds-ptr (dx12-offsetof "Dx12RenderPassDsDesc" "depth_clear_value")))
             (scv (+ ds-ptr (dx12-offsetof "Dx12RenderPassDsDesc" "stencil_clear_value")))
             (raw-dfmt (gfx-depth-target-format g))
             (dfmt (if (zerop raw-dfmt) (dx12-value "DXGI_FORMAT_D24_UNORM_S8_UINT") raw-dfmt)))
        (dx12-set a "Dx12RenderPassDsDesc" ds-ptr
                  :cpu-descriptor dsv-val
                  :depth-begin-access depth-begin-access
                  :stencil-begin-access depth-begin-access
                  :depth-end-access depth-end-access
                  :stencil-end-access depth-end-access)
        (dx12-set a "Dx12ClearValue" dcv
                  :format dfmt :depth clear-depth :stencil clear-stencil :is-depth 1)
        (dx12-set a "Dx12ClearValue" scv
                  :format dfmt :depth clear-depth :stencil clear-stencil :is-depth 1)))
    (host-dx12-cmd-begin-render-pass cmd n rt-arr ds-ptr flags)))

(defun dx12-emit-end-render-pass (cmd)
  (host-dx12-cmd-end-render-pass cmd))

(defun dx12-emit-clear-rtv (a cmd rtv r g b alpha x y width height)
  (let ((rgba (dx12-alloc a "float" 4))
        (rect (if (> width 0) (dx12-alloc a "Dx12Rect") 0)))
    (dx12a-put32 a (+ (dx12a-off a rgba) 0) (f32-bits r))
    (dx12a-put32 a (+ (dx12a-off a rgba) 4) (f32-bits g))
    (dx12a-put32 a (+ (dx12a-off a rgba) 8) (f32-bits b))
    (dx12a-put32 a (+ (dx12a-off a rgba) 12) (f32-bits alpha))
    (when (/= rect 0)
      (dx12-set a "Dx12Rect" rect
                :left x :top y :right (+ x width) :bottom (+ y height)))
    (host-dx12-cmd-clear-render-target-view cmd rtv rgba (if (/= rect 0) 1 0) rect)))

(defun dx12-emit-clear-dsv (a cmd dsv aspects depth stencil x y width height)
  (let ((flags (logior (if (logtest aspects 2) (dx12-value "D3D12_CLEAR_FLAG_DEPTH") 0)
                       (if (logtest aspects 4) (dx12-value "D3D12_CLEAR_FLAG_STENCIL") 0)))
        (rect (if (> width 0) (dx12-alloc a "Dx12Rect") 0)))
    (when (/= rect 0)
      (dx12-set a "Dx12Rect" rect
                :left x :top y :right (+ x width) :bottom (+ y height)))
    (when (/= flags 0)
      (host-dx12-cmd-clear-depth-stencil-view cmd dsv flags depth stencil
                                               (if (/= rect 0) 1 0) rect))))

;; ---- draws ----

(defun dx12-emit-draw (cmd topology first count instances base-instance &optional (patch-points 0))
  (dx12-emit-topology cmd topology patch-points)
  (dx12-op-case draw (:kind (gfx-code draw-kind direct))
    (("ID3D12GraphicsCommandList" "DrawInstanced")
     (host-dx12-cmd-draw-instanced cmd count instances first base-instance))))

(defun dx12-emit-draw-indexed (cmd topology count instances first-index base-vertex base-instance &optional (patch-points 0))
  (dx12-emit-topology cmd topology patch-points)
  (dx12-op-case draw (:kind (gfx-code draw-kind indexed))
    (("ID3D12GraphicsCommandList" "DrawIndexedInstanced")
     (host-dx12-cmd-draw-indexed-instanced cmd count instances first-index base-vertex base-instance))))

;; ---- PSO & root signature emitters ----

(defun dx12-emit-empty-root-signature (a device flags)
  (let ((desc (dx12-alloc a "Dx12RootSignatureDesc")))
    (dx12-set a "Dx12RootSignatureDesc" desc
              :parameters 0 :num-parameters 0
              :static-samplers 0 :num-static-samplers 0
              :flags flags)
    (host-dx12-create-root-signature device desc)))

(defun dx12-emit-graphics-pipeline (a device root-sig g vs-size ps-size &optional (hs-size 0) (ds-size 0) (gs-size 0))
  (let* ((hs-ptr (gfx-ref g program (gfx-code shade-stage tess-control) identity))
         (ds-ptr (gfx-ref g program (gfx-code shade-stage tess-eval) identity))
         (gs-ptr (gfx-ref g program (gfx-code shade-stage geometry) identity))
         (pp (gfx-ref g primitive patch-points)))
    (when (and (or (/= hs-ptr 0) (/= ds-ptr 0) (> hs-size 0) (> ds-size 0)
                   (= (gfx-primitive-topology g) (gfx-code topology patch-list)))
               (or (= hs-ptr 0) (= ds-ptr 0) (= hs-size 0) (= ds-size 0)
                   (/= (gfx-primitive-topology g) (gfx-code topology patch-list))
                   (< pp 1) (> pp 32)))
      (return-from dx12-emit-graphics-pipeline 0))
    (let* ((desc (dx12-alloc a "Dx12GraphicsPipelineDesc"))
         (elems (dx12-alloc a "Dx12InputElementDesc" 16))
         (nelems 0)
         (rt-base (+ desc (dx12-offsetof "Dx12GraphicsPipelineDesc" "rt_blend")))
         (rtv-base (+ desc (dx12-offsetof "Dx12GraphicsPipelineDesc" "rtv_formats")))
         (nrtv (gfx-trim-rtv-count g))
         (dclip (if (zerop (gfx-raster-depth-clip g)) 1 0))
         (db-en (/= (gfx-depth-bias-enable g) 0))
         (st-rmask (logand (gfx-ref g stencil-face 0 compare-mask) #xFF))
         (st-wmask (logand (gfx-ref g stencil-face 0 write-mask) #xFF))
         (logic-en (core::gfx-effective-logic-op-enable g))
         (eff-logic-op (if (/= logic-en 0)
                           (gfx->dx12 logic-op (gfx-logic-op-op g))
                           (dx12-value "D3D12_LOGIC_OP_NOOP"))))
    (dotimes (i 16)
      (when (/= (gfx-ref g vertex-attribute i enable) 0)
        (let* ((slot (gfx-ref g vertex-attribute i binding))
               (fmt (gfx-ref g vertex-attribute i format))
               (align (dx12-vertex-format-align fmt)))
          (when (and (< slot 16) (> align 0))
            (let* ((raw-off (gfx-ref g vertex-attribute i offset))
                   (off (if (= raw-off #xFFFFFFFF)
                            raw-off
                            (- raw-off (logand raw-off (1- align))))))
              (dx12-set a "Dx12InputElementDesc" (dx12-elt "Dx12InputElementDesc" elems nelems)
                        :semantic-name 0
                        :semantic-index i
                        :format fmt
                        :input-slot slot
                        :aligned-byte-offset off
                        :input-slot-class (gfx->dx12 input-rate (gfx-ref g vertex-binding slot input-rate))
                        :instance-data-step-rate
                        (if (= (gfx-ref g vertex-binding slot input-rate) (gfx-code input-rate instance))
                            (gfx-ref g vertex-binding slot divisor)
                            0))
              (incf nelems))))))
    (dx12-set a "Dx12GraphicsPipelineDesc" desc
              :root-signature root-sig
              :vs-bytecode (gfx-ref g program 0 identity)
              :vs-size vs-size
              :ps-bytecode (gfx-ref g program 1 identity)
              :ps-size ps-size
              :input-elements (if (> nelems 0) elems 0)
              :num-input-elements nelems
              :primitive-topology-type (dx12-resolve-topology-type (gfx-primitive-topology g))
              :fill-mode (gfx->dx12 polygon-mode (gfx-raster-polygon-mode-front g))
              :cull-mode (gfx->dx12 cull-mode (gfx-raster-cull-mode g))
              :front-ccw (gfx->dx12 front-face (gfx-raster-front-face g))
              :depth-clip-disable dclip
              :depth-bias (if db-en (truncate (gfx-depth-bias-constant g)) 0)
              :depth-bias-clamp (if db-en (gfx-depth-bias-clamp g) 0.0)
              :slope-scaled-depth-bias (if db-en (gfx-depth-bias-slope g) 0.0)
              :depth-enable (gfx-depth-test g)
              :depth-write (gfx-depth-write g)
              :depth-func (gfx->dx12 compare-op (gfx-depth-compare g))
              :stencil-enable (gfx-stencil-test g)
              :stencil-read-mask st-rmask
              :stencil-read-mask-zero (if (zerop st-rmask) 1 0)
              :stencil-write-mask st-wmask
              :stencil-write-mask-zero (if (zerop st-wmask) 1 0)
              "front_face.stencil_fail_op" (gfx->dx12 stencil-op (gfx-ref g stencil-face 0 fail-op))
              "front_face.stencil_depth_fail_op" (gfx->dx12 stencil-op (gfx-ref g stencil-face 0 depth-fail-op))
              "front_face.stencil_pass_op" (gfx->dx12 stencil-op (gfx-ref g stencil-face 0 pass-op))
              "front_face.stencil_func" (gfx->dx12 compare-op (gfx-ref g stencil-face 0 compare))
              "back_face.stencil_fail_op" (gfx->dx12 stencil-op (gfx-ref g stencil-face 1 fail-op))
              "back_face.stencil_depth_fail_op" (gfx->dx12 stencil-op (gfx-ref g stencil-face 1 depth-fail-op))
              "back_face.stencil_pass_op" (gfx->dx12 stencil-op (gfx-ref g stencil-face 1 pass-op))
              "back_face.stencil_func" (gfx->dx12 compare-op (gfx-ref g stencil-face 1 compare))
              :alpha-to-coverage (gfx-multisample-alpha-to-coverage g)
              :independent-blend (if (/= logic-en 0) 0 1)
              :sample-mask (gfx-multisample-sample-mask g)
              :num-render-targets nrtv
              :dsv-format (gfx-depth-target-format g)
              :sample-count (max 1 (gfx-multisample-samples g))
              :ib-strip-cut-value (dx12-resolve-strip-cut g)
              :hs-bytecode (if (> hs-size 0) hs-ptr 0)
              :hs-size hs-size
              :ds-bytecode (if (> ds-size 0) ds-ptr 0)
              :ds-size ds-size
              :gs-bytecode (if (> gs-size 0) gs-ptr 0)
              :gs-size gs-size)
    (dotimes (c 8)
      (let* ((wmask (if (zerop (gfx-ref g blend c write-enable))
                        0
                        (logand (gfx-ref g blend c write-mask) #xF)))
             (rb (dx12-elt "Dx12RtBlendDesc" rt-base c)))
        (dx12-set a "Dx12RtBlendDesc" rb
                  :blend-enable (if (/= logic-en 0) 0 (gfx-ref g blend c enable))
                  :logic-op-enable (if (and (/= logic-en 0) (= c 0)) 1 0)
                  :src-blend (gfx->dx12 blend-factor (gfx-ref g blend c src-color)
                                        (dx12-value "D3D12_BLEND_ONE"))
                  :dest-blend (gfx->dx12 blend-factor (gfx-ref g blend c dst-color)
                                         (dx12-value "D3D12_BLEND_ZERO"))
                  :blend-op (gfx->dx12 blend-op (gfx-ref g blend c color-op)
                                       (dx12-value "D3D12_BLEND_OP_ADD"))
                  :src-blend-alpha (dx12-alpha-blend-factor (gfx-ref g blend c src-alpha)
                                                            (dx12-value "D3D12_BLEND_ONE"))
                  :dest-blend-alpha (dx12-alpha-blend-factor (gfx-ref g blend c dst-alpha)
                                                             (dx12-value "D3D12_BLEND_ZERO"))
                  :blend-op-alpha (gfx->dx12 blend-op (gfx-ref g blend c alpha-op)
                                             (dx12-value "D3D12_BLEND_OP_ADD"))
                  :logic-op (if (and (/= logic-en 0) (= c 0)) eff-logic-op (dx12-value "D3D12_LOGIC_OP_NOOP"))
                  :write-mask wmask
                  :write-mask-none (if (zerop wmask) 1 0))
        (dx12a-put32 a (+ (dx12a-off a rtv-base) (* c 4))
                     (gfx-ref g color-target c format))))
    (host-dx12-create-graphics-pipeline-state device desc))))

(defun dx12-emit-state (a cmd g)
  "emit dynamic Direct3D 12 command-list state matching core:gfx G"
  (dx12-emit-viewports a cmd g)
  (dx12-emit-scissors a cmd g)
  (dx12-emit-topology cmd (gfx-primitive-topology g) (gfx-ref g primitive patch-points))
  (dx12-emit-blend-factor a cmd
                          (gfx-blend-constant-r g)
                          (gfx-blend-constant-g g)
                          (gfx-blend-constant-b g)
                          (gfx-blend-constant-a g))
  (dx12-emit-stencil-ref cmd (gfx-ref g stencil-face 0 reference))
  (dx12-emit-vertex-buffers a cmd g)
  (let* ((ib-addr (gfx-index-address g))
         (ib-loc (if (zerop ib-addr)
                     (+ (gfx-index-buffer g) (gfx-index-offset g))
                     ib-addr)))
    (when (/= ib-loc 0)
      (dx12-emit-index-buffer a cmd
                              ib-loc
                              (ldb (byte 32 0) (gfx-index-size g))
                              (gfx-index-type g))))
  (dx12-emit-render-targets a cmd g))
