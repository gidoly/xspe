;;;; pipe.lisp - Direct3D 12 PSO and Root Signature baking and application.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; D3D12 splits pipeline state cleanly into two immutable COM objects:
;;;;   1. ID3D12PipelineState (monolithic PSO): shaders, input layout, topology
;;;;      class, rasterizer, depth/stencil, blend, MSAA, RTV/DSV formats.
;;;;   2. ID3D12RootSignature: descriptor tables, root CBV/SRV/UAVs, 32-bit
;;;;      constants, static samplers, and IA flags.
;;;; Dynamic command-list state (viewports, scissors, blend factor, stencil ref,
;;;; full primitive topology, VB strides/buffers, IB, RTVs) stays outside the PSO.

(in-package :isa.dx12)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *dx12-pipeline-writes*
    '((program identity)
      (vertex-attribute enable) (vertex-attribute binding)
      (vertex-attribute format) (vertex-attribute offset)
      (vertex-binding input-rate) (vertex-binding divisor)
      (primitive topology) (primitive patch-points)
      (raster polygon-mode-front) (raster polygon-mode-back) (raster cull-mode)
      (raster front-face) (raster depth-clip) (raster depth-clamp)
      (depth-bias enable) (depth-bias constant) (depth-bias clamp) (depth-bias slope)
      (depth test) (depth write) (depth compare) (depth bounds-test)
      (stencil test)
      (stencil-face fail-op) (stencil-face pass-op) (stencil-face depth-fail-op)
      (stencil-face compare) (stencil-face compare-mask) (stencil-face write-mask)
      (multisample samples) (multisample sample-mask) (multisample alpha-to-coverage)
      (color-target count) (color-target format)
      (depth-target format)
      (blend count) (blend enable)
      (blend src-color) (blend dst-color) (blend color-op)
      (blend src-alpha) (blend dst-alpha) (blend alpha-op)
      (blend write-mask) (blend write-enable)
      (logic-op enable) (logic-op op))
    "all core:gfx fields owned by a Direct3D 12 graphics ID3D12PipelineState")

  (defun dx12-pipeline-writes ()
    *dx12-pipeline-writes*))

(defmacro define-dx12-pipeline-bake ()
  `(defun dx12-pipeline-bake (m desc)
     "bake a Dx12GraphicsPipelineDesc at arena address DESC into M and return its 1-based handle"
     (let* ((a (dx12-model-arena m))
            (g (make-gfx))
            (gfx g)
            (rs (dx12-read a "Dx12GraphicsPipelineDesc" desc :root-signature))
            (vs (dx12-read a "Dx12GraphicsPipelineDesc" desc :vs-bytecode))
            (ps (dx12-read a "Dx12GraphicsPipelineDesc" desc :ps-bytecode))
            (elems (dx12-read a "Dx12GraphicsPipelineDesc" desc :input-elements))
            (nelems (dx12-read a "Dx12GraphicsPipelineDesc" desc :num-input-elements))
            (topo-type (dx12-read a "Dx12GraphicsPipelineDesc" desc :primitive-topology-type))
            (fill (dx12-read a "Dx12GraphicsPipelineDesc" desc :fill-mode))
            (cull (dx12-read a "Dx12GraphicsPipelineDesc" desc :cull-mode))
            (front-ccw (dx12-read a "Dx12GraphicsPipelineDesc" desc :front-ccw))
            (clip-dis (dx12-read a "Dx12GraphicsPipelineDesc" desc :depth-clip-disable))
            (dbias (dx12-read a "Dx12GraphicsPipelineDesc" desc :depth-bias))
            (dbias-clamp (dx12-read a "Dx12GraphicsPipelineDesc" desc :depth-bias-clamp))
            (dbias-slope (dx12-read a "Dx12GraphicsPipelineDesc" desc :slope-scaled-depth-bias))
            (depth-en (dx12-read a "Dx12GraphicsPipelineDesc" desc :depth-enable))
            (depth-wr (dx12-read a "Dx12GraphicsPipelineDesc" desc :depth-write))
            (depth-fn (dx12-read a "Dx12GraphicsPipelineDesc" desc :depth-func))
            (stencil-en (dx12-read a "Dx12GraphicsPipelineDesc" desc :stencil-enable))
            (st-rmask (dx12-read a "Dx12GraphicsPipelineDesc" desc :stencil-read-mask))
            (st-rmask-zero (dx12-read a "Dx12GraphicsPipelineDesc" desc :stencil-read-mask-zero))
            (st-wmask (dx12-read a "Dx12GraphicsPipelineDesc" desc :stencil-write-mask))
            (st-wmask-zero (dx12-read a "Dx12GraphicsPipelineDesc" desc :stencil-write-mask-zero))
            (a2c (dx12-read a "Dx12GraphicsPipelineDesc" desc :alpha-to-coverage))
            (ind-blend (dx12-read a "Dx12GraphicsPipelineDesc" desc :independent-blend))
            (smask (dx12-read a "Dx12GraphicsPipelineDesc" desc :sample-mask))
            (nrtv (min (dx12-read a "Dx12GraphicsPipelineDesc" desc :num-render-targets) 8))
            (dsv-fmt (dx12-read a "Dx12GraphicsPipelineDesc" desc :dsv-format))
            (scount (dx12-read a "Dx12GraphicsPipelineDesc" desc :sample-count)))
       ;; shaders: vertex (0) and pixel/fragment (1)
       (setf (gs program 0 identity) vs
             (gs program 1 identity) ps)
       ;; input layout
       (dotimes (i 16)
         (setf (gs vertex-attribute i enable) 0))
       (when (/= elems 0)
         (dotimes (i (min nelems 16))
           (let* ((el (dx12-elt "Dx12InputElementDesc" elems i))
                  (slot (min (dx12-read a "Dx12InputElementDesc" el :input-slot) 15))
                  (fmt (dx12-read a "Dx12InputElementDesc" el :format))
                  (off (dx12-read a "Dx12InputElementDesc" el :aligned-byte-offset))
                  (cls (dx12-read a "Dx12InputElementDesc" el :input-slot-class))
                  (step (dx12-read a "Dx12InputElementDesc" el :instance-data-step-rate)))
             (setf (gs vertex-attribute i enable) 1
                   (gs vertex-attribute i binding) slot
                   (gs vertex-attribute i format) fmt
                   (gs vertex-attribute i offset) off
                   (gs vertex-binding slot input-rate) (dx12->gfx input-rate cls)
                   (gs vertex-binding slot divisor) (if (zerop step) 1 step)))))
       ;; topology type -> default canonical topology for that class
       (case topo-type
         (1 (setf (gs primitive topology) (gfx-code topology point-list)))
         (2 (setf (gs primitive topology) (gfx-code topology line-list)))
         ((0 3) (setf (gs primitive topology) (gfx-code topology triangle-list)))
         (4 (setf (gs primitive patch-points) 1))
         (t (error "unknown D3D12_PRIMITIVE_TOPOLOGY_TYPE ~S (expected 0..4)" topo-type)))
       ;; rasterizer state (dx12.c defaults fill_mode 0->SOLID, cull_mode 0->NONE)
       (let ((pm (if (zerop fill)
                     (gfx-code polygon-mode fill)
                     (dx12->gfx polygon-mode fill)))
             (cm (if (zerop cull)
                     (gfx-code cull-mode none)
                     (dx12->gfx cull-mode cull)))
             (ff (dx12->gfx front-face (dx12-bool front-ccw)))
             (clip (if (zerop clip-dis) 1 0)))
         (setf (gs raster polygon-mode-front) pm
               (gs raster polygon-mode-back) pm
               (gs raster cull-mode) cm
               (gs raster front-face) ff
               (gs raster depth-clip) clip
               (gs raster depth-clamp) (if (zerop clip) 1 0)))
       ;; depth bias, depth & stencil
       (setf (gs depth-bias enable) (if (and (zerop dbias) (= dbias-clamp 0.0) (= dbias-slope 0.0)) 0 1)
             (gs depth-bias constant) (float dbias 1.0)
             (gs depth-bias clamp) dbias-clamp
             (gs depth-bias slope) dbias-slope
             (gs depth test) (dx12-bool depth-en)
             (gs depth write) (dx12-bool depth-wr)
             (gs depth compare) (if (zerop depth-fn)
                                    (gfx-code compare-op less)
                                    (dx12->gfx compare-op depth-fn))
             (gs depth bounds-test) 0
             (gs stencil test) (dx12-bool stencil-en))
       (let ((rmask (if (not (zerop st-rmask-zero)) 0 (if (zerop st-rmask) #xFF (logand st-rmask #xFF))))
             (wmask (if (not (zerop st-wmask-zero)) 0 (if (zerop st-wmask) #xFF (logand st-wmask #xFF))))
             (f0 (+ desc (dx12-offsetof "Dx12GraphicsPipelineDesc" "front_face")))
             (f1 (+ desc (dx12-offsetof "Dx12GraphicsPipelineDesc" "back_face"))))
         (dotimes (face 2)
           (let* ((fp (if (zerop face) f0 f1))
                  (fop (dx12-read a "Dx12StencilOpDesc" fp :stencil-fail-op))
                  (dfop (dx12-read a "Dx12StencilOpDesc" fp :stencil-depth-fail-op))
                  (pop (dx12-read a "Dx12StencilOpDesc" fp :stencil-pass-op))
                  (sfn (dx12-read a "Dx12StencilOpDesc" fp :stencil-func)))
             (setf (gs stencil-face face fail-op) (if (zerop fop) (gfx-code stencil-op keep) (dx12->gfx stencil-op fop))
                   (gs stencil-face face pass-op) (if (zerop pop) (gfx-code stencil-op keep) (dx12->gfx stencil-op pop))
                   (gs stencil-face face depth-fail-op) (if (zerop dfop) (gfx-code stencil-op keep) (dx12->gfx stencil-op dfop))
                   (gs stencil-face face compare) (if (zerop sfn) (gfx-code compare-op always) (dx12->gfx compare-op sfn))
                   (gs stencil-face face compare-mask) rmask
                   (gs stencil-face face write-mask) wmask))))
       ;; multisample
       (setf (gs multisample samples) (if (zerop scount) 1 scount)
             (gs multisample sample-mask) (if (zerop smask) #xFFFFFFFF smask)
             (gs multisample alpha-to-coverage) (dx12-bool a2c))
       ;; render target formats and per-target blend
       (setf (gs color-target count) nrtv
             (gs blend count) nrtv
             (gs depth-target format) dsv-fmt)
       (let* ((rt0 (+ desc (dx12-offsetof "Dx12GraphicsPipelineDesc" "rt_blend")))
              (logic-en (dx12-read a "Dx12RtBlendDesc" rt0 :logic-op-enable))
              (logic-op (dx12-read a "Dx12RtBlendDesc" rt0 :logic-op)))
         (setf (gs logic-op enable) (dx12-bool logic-en)
               (gs logic-op op) (dx12->gfx logic-op logic-op))
         (dotimes (c 8)
           (let ((fmt-off (+ desc (dx12-offsetof "Dx12GraphicsPipelineDesc" "rtv_formats") (* c 4)))
                 (src-idx (if (zerop ind-blend) 0 c)))
             (setf (gs color-target c format) (dx12a-get32 a (- fmt-off (dx12a-base a))))
             (let* ((rb (dx12-elt "Dx12RtBlendDesc" rt0 src-idx))
                    (b-en (dx12-read a "Dx12RtBlendDesc" rb :blend-enable))
                    (sc (dx12-read a "Dx12RtBlendDesc" rb :src-blend))
                    (dc (dx12-read a "Dx12RtBlendDesc" rb :dest-blend))
                    (cop (dx12-read a "Dx12RtBlendDesc" rb :blend-op))
                    (sa (dx12-read a "Dx12RtBlendDesc" rb :src-blend-alpha))
                    (da (dx12-read a "Dx12RtBlendDesc" rb :dest-blend-alpha))
                    (aop (dx12-read a "Dx12RtBlendDesc" rb :blend-op-alpha))
                    (wm (dx12-read a "Dx12RtBlendDesc" rb :write-mask))
                    (wm-none (dx12-read a "Dx12RtBlendDesc" rb :write-mask-none))
                    (mask (if (not (zerop wm-none)) 0 (if (zerop wm) #xF (logand wm #xF)))))
               (setf (gs blend c enable) (dx12-bool b-en)
                     (gs blend c src-color) (if (zerop sc) (gfx-code blend-factor one) (dx12->gfx blend-factor sc))
                     (gs blend c dst-color) (if (zerop dc) (gfx-code blend-factor zero) (dx12->gfx blend-factor dc))
                     (gs blend c color-op) (if (zerop cop) (gfx-code blend-op add) (dx12->gfx blend-op cop))
                     (gs blend c src-alpha) (if (zerop sa) (gfx-code blend-factor one) (dx12->gfx blend-factor sa))
                     (gs blend c dst-alpha) (if (zerop da) (gfx-code blend-factor zero) (dx12->gfx blend-factor da))
                     (gs blend c alpha-op) (if (zerop aop) (gfx-code blend-op add) (dx12->gfx blend-op aop))
                     (gs blend c write-mask) mask
                     (gs blend c write-enable) (if (zerop mask) 0 1))))))
       (let ((k (dx12-model-pipe-count m)))
         (when (>= k (length (dx12-model-pipes m)))
           (error "dx12 pipeline table full (~D pipelines, capacity ~D)"
                  k (length (dx12-model-pipes m))))
         (setf (aref (dx12-model-pipes m) k) g
               (aref (dx12-model-pipe-root-sigs m) k) rs
               (dx12-model-pipe-count m) (1+ k))
         k))))

(define-dx12-pipeline-bake)

(defun dx12-pipeline-apply (m pso)
  "apply baked PSO handle PSO to M's live core:gfx state"
  (when (or (<= pso 0) (>= pso (dx12-model-pipe-count m)) (null (aref (dx12-model-pipes m) pso)))
    (error "invalid DX12 pipeline handle ~S (allocated 1..~D)"
           pso (1- (dx12-model-pipe-count m))))
  (let ((src (aref (dx12-model-pipes m) pso))
        (dst (dx12-model-gfx m)))
    (setf (dx12-model-current-pso m) pso)
    (let ((gfx dst))
      (setf (gs pipeline handle) pso
            (gs program 0 identity) (gfx-ref src program 0 identity)
            (gs program 1 identity) (gfx-ref src program 1 identity)
            (gs primitive topology) (gfx-primitive-topology src)
            (gs primitive patch-points) (gfx-primitive-patch-points src)
            (gs raster polygon-mode-front) (gfx-raster-polygon-mode-front src)
            (gs raster polygon-mode-back) (gfx-raster-polygon-mode-back src)
            (gs raster cull-mode) (gfx-raster-cull-mode src)
            (gs raster front-face) (gfx-raster-front-face src)
            (gs raster depth-clip) (gfx-raster-depth-clip src)
            (gs raster depth-clamp) (gfx-raster-depth-clamp src)
            (gs depth-bias enable) (gfx-depth-bias-enable src)
            (gs depth-bias constant) (gfx-depth-bias-constant src)
            (gs depth-bias clamp) (gfx-depth-bias-clamp src)
            (gs depth-bias slope) (gfx-depth-bias-slope src)
            (gs depth test) (gfx-depth-test src)
            (gs depth write) (gfx-depth-write src)
            (gs depth compare) (gfx-depth-compare src)
            (gs depth bounds-test) (gfx-depth-bounds-test src)
            (gs stencil test) (gfx-stencil-test src)
            (gs multisample samples) (gfx-multisample-samples src)
            (gs multisample sample-mask) (gfx-multisample-sample-mask src)
            (gs multisample alpha-to-coverage) (gfx-multisample-alpha-to-coverage src)
            (gs color-target count) (gfx-color-target-count src)
            (gs depth-target format) (gfx-depth-target-format src)
            (gs blend count) (gfx-blend-count src)
            (gs logic-op enable) (gfx-logic-op-enable src)
            (gs logic-op op) (gfx-logic-op-op src))
      (dotimes (face 2)
        (setf (gs stencil-face face fail-op) (gfx-ref src stencil-face face fail-op)
              (gs stencil-face face pass-op) (gfx-ref src stencil-face face pass-op)
              (gs stencil-face face depth-fail-op) (gfx-ref src stencil-face face depth-fail-op)
              (gs stencil-face face compare) (gfx-ref src stencil-face face compare)
              (gs stencil-face face compare-mask) (gfx-ref src stencil-face face compare-mask)
              (gs stencil-face face write-mask) (gfx-ref src stencil-face face write-mask)))
      (dotimes (i 16)
        (setf (gs vertex-attribute i enable) (gfx-ref src vertex-attribute i enable)
              (gs vertex-attribute i binding) (gfx-ref src vertex-attribute i binding)
              (gs vertex-attribute i format) (gfx-ref src vertex-attribute i format)
              (gs vertex-attribute i offset) (gfx-ref src vertex-attribute i offset)
              (gs vertex-binding i input-rate) (gfx-ref src vertex-binding i input-rate)
              (gs vertex-binding i divisor) (gfx-ref src vertex-binding i divisor)))
      (dotimes (c 8)
        (setf (gs color-target c format) (gfx-ref src color-target c format)
              (gs blend c enable) (gfx-ref src blend c enable)
              (gs blend c src-color) (gfx-ref src blend c src-color)
              (gs blend c dst-color) (gfx-ref src blend c dst-color)
              (gs blend c color-op) (gfx-ref src blend c color-op)
              (gs blend c src-alpha) (gfx-ref src blend c src-alpha)
              (gs blend c dst-alpha) (gfx-ref src blend c dst-alpha)
              (gs blend c alpha-op) (gfx-ref src blend c alpha-op)
              (gs blend c write-mask) (gfx-ref src blend c write-mask)
              (gs blend c write-enable) (gfx-ref src blend c write-enable))))))

(defun dx12-root-sig-bake (m desc)
  "record a Dx12RootSignatureDesc at arena address DESC in M and return its 1-based handle"
  (let* ((a (dx12-model-arena m))
         (nparams (dx12-read a "Dx12RootSignatureDesc" desc :num-parameters))
         (nsamplers (dx12-read a "Dx12RootSignatureDesc" desc :num-static-samplers))
         (flags (dx12-read a "Dx12RootSignatureDesc" desc :flags))
         (k (dx12-model-root-sig-count m)))
    (when (>= k (length (dx12-model-root-sigs m)))
      (error "dx12 root signature table full (~D entries, capacity ~D)"
             k (length (dx12-model-root-sigs m))))
    (setf (aref (dx12-model-root-sigs m) k)
          (list :num-parameters nparams :num-static-samplers nsamplers :flags flags)
          (dx12-model-root-sig-count m) (1+ k))
    k))

;; ---- DEFDX12 bindings for PSO / Root Signature creation & SetPipelineState ----

(defdx12 ("ID3D12Device" "CreateGraphicsPipelineState") (p-desc riid pp-pipeline-state)
  "bake a graphics ID3D12PipelineState from P-DESC"
  (:cost :bake)
  (declare (ignore riid))
  (let ((pso (dx12-pipeline-bake m p-desc)))
    (when (/= pp-pipeline-state 0)
      (dx12a-put64 (dx12-model-arena m) (dx12a-off (dx12-model-arena m) pp-pipeline-state) pso))
    pso))

(defdx12 ("ID3D12Device" "CreateRootSignature")
    (node-mask p-blob-with-root-signature blob-length-in-bytes riid pp-root-signature)
  "create an ID3D12RootSignature object from descriptor/blob"
  (:cost :bake)
  (declare (ignore node-mask blob-length-in-bytes riid))
  (let ((rs (if (/= p-blob-with-root-signature 0)
                (dx12-root-sig-bake m p-blob-with-root-signature)
                (let ((k (dx12-model-root-sig-count m)))
                  (setf (aref (dx12-model-root-sigs m) k) (list :empty t)
                        (dx12-model-root-sig-count m) (1+ k))
                  k))))
    (when (/= pp-root-signature 0)
      (dx12a-put64 (dx12-model-arena m) (dx12a-off (dx12-model-arena m) pp-root-signature) rs))
    rs))

(defmacro define-dx12-set-pipeline-state ()
  `(defdx12 ("ID3D12GraphicsCommandList" "SetPipelineState") (p-pipeline-state)
     "bind a baked ID3D12PipelineState to the graphics command list"
     (:cost :pipeline)
     (:writes (pipeline handle) ,@*dx12-pipeline-writes*)
     (dx12-pipeline-apply m p-pipeline-state)))

(define-dx12-set-pipeline-state)

(defdx12 ("ID3D12GraphicsCommandList" "SetGraphicsRootSignature") (p-root-signature)
  "bind an ID3D12RootSignature for graphics root arguments"
  (:cost :bind)
  (setf (dx12-model-graphics-root-sig m) p-root-signature))

(defdx12 ("ID3D12GraphicsCommandList" "SetComputeRootSignature") (p-root-signature)
  "bind an ID3D12RootSignature for compute root arguments"
  (:cost :bind)
  (setf (dx12-model-compute-root-sig m) p-root-signature))
