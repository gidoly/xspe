;;;; dx12_dynamic_state.lisp - DX12 dynamic-state ops, PSO-key masking, and DX12_OFF fallback tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun trace-has-p (name)
  (not (null (member name *dx12-trace* :key #'car :test #'string=))))

(defun trace-count (name)
  (count name *dx12-trace* :key #'car :test #'string=))

(defun dx12-dynamic-state-main ()
  (let ((p *present*) (g (make-gfx)))
    (present-open 64 64 2)
    (present-frame p)
    (setf (gfx-ref g program 0 identity) #x1001
          (gfx-ref g program 1 identity) #x2002
          (gfx-ref g viewport count) 1
          (gfx-ref g viewport 0 width) 64.0 (gfx-ref g viewport 0 height) 64.0
          (gfx-ref g viewport 0 max-depth) 1.0
          (gfx-ref g scissor count) 1
          (gfx-ref g scissor 0 width) 64 (gfx-ref g scissor 0 height) 64
          (gfx-ref g primitive topology) (gfx-code topology triangle-list)
          (gfx-ref g color-target 0 format) (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")
          (gfx-ref g depth-target format) (dx12-value "DXGI_FORMAT_D24_UNORM_S8_UINT"))

    ;; 1. Dynamic depth bias (OPTIONS16 + CommandList9::RSSetDepthBias)
    (let ((*dx12-reference-features* nil) (*dx12-reference-off* nil))
      (setf (gfx-depth-bias-enable g) 0
            (gfx-depth-bias-constant g) 0.0
            (gfx-depth-bias-clamp g) 0.0
            (gfx-depth-bias-slope g) 0.0)
      (let ((k0 (dx12-pipeline-key g)))
        (setf (gfx-depth-bias-enable g) 1
              (gfx-depth-bias-constant g) -2.0
              (gfx-depth-bias-clamp g) 0.5
              (gfx-depth-bias-slope g) -1.5)
        (let ((k1 (dx12-pipeline-key g)))
          (setf (gfx-depth-bias-constant g) 4.0
                (gfx-depth-bias-clamp g) 0.0
                (gfx-depth-bias-slope g) 2.5)
          (let ((k2 (dx12-pipeline-key g)))
            (check "dyn depth-bias: enable 0 vs 1 same PSO key" k1 k0)
            (check "dyn depth-bias: different values same PSO key" k2 k0))))
      ;; Dynamic emit + dirty elision
      (present-invalidate-dyn-state p)
      (let ((*dx12-trace* nil) (ar (pr-arena p)) (cmd (pr-cmd p)))
        (present-emit-dynamic-state p ar cmd g)
        (check "dyn depth-bias: emitted on first draw" (trace-count "host_dx12_cmd_rs_set_depth_bias") 1)
        (present-emit-dynamic-state p ar cmd g)
        (check "dyn depth-bias: elided when unchanged" (trace-count "host_dx12_cmd_rs_set_depth_bias") 1)
        (setf (gfx-depth-bias-slope g) -3.0)
        (present-emit-dynamic-state p ar cmd g)
        (check "dyn depth-bias: re-emitted on change" (trace-count "host_dx12_cmd_rs_set_depth_bias") 2)))

    ;; Depth bias disabled via DX12_OFF / unsupported -> differentiates PSO key & no dynamic emit
    (let ((*dx12-reference-features* :none) (*dx12-reference-off* nil))
      (setf (gfx-depth-bias-enable g) 0)
      (let ((k0 (dx12-pipeline-key g)))
        (setf (gfx-depth-bias-enable g) 1
              (gfx-depth-bias-constant g) -2.0
              (gfx-depth-bias-clamp g) 0.0
              (gfx-depth-bias-slope g) -1.0)
        (let ((k1 (dx12-pipeline-key g)))
          (setf (gfx-depth-bias-constant g) 3.0)
          (let ((k2 (dx12-pipeline-key g)))
            (check "baked depth-bias: enable 0 vs 1 distinct PSO keys" (/= k1 k0) t)
            (check "baked depth-bias: different values distinct PSO keys" (/= k2 k1) t))))
      (present-invalidate-dyn-state p)
      (let ((*dx12-trace* nil) (ar (pr-arena p)) (cmd (pr-cmd p)))
        (present-emit-dynamic-state p ar cmd g)
        (check "baked depth-bias: no RSSetDepthBias emitted" (trace-has-p "host_dx12_cmd_rs_set_depth_bias") nil)))

    ;; DX12_OFF by command name also disables dynamic depth bias
    (let ((*dx12-reference-features* nil)
          (*dx12-reference-off* (list (dx12-key-hash "ID3D12GraphicsCommandList9::RSSetDepthBias"))))
      (check "DX12_OFF cmd disables dynamic depth-bias cap" (present-cap-dynamic-depth-bias) 0))

    ;; 2. Dynamic index buffer strip cut (OPTIONS15 + CommandList9::IASetIndexBufferStripCutValue)
    (let ((*dx12-reference-features* nil) (*dx12-reference-off* nil))
      (setf (gfx-primitive-restart g) 0)
      (let ((k0 (dx12-pipeline-key g)))
        (setf (gfx-primitive-restart g) 1
              (gfx-primitive-restart-index g) #xFFFF)
        (let ((k1 (dx12-pipeline-key g)))
          (setf (gfx-primitive-restart-index g) #xFFFFFFFF)
          (let ((k2 (dx12-pipeline-key g)))
            (check "dyn strip-cut: disabled vs 0xFFFF same PSO key" k1 k0)
            (check "dyn strip-cut: 0xFFFF vs 0xFFFFFFFF same PSO key" k2 k0))))
      (present-invalidate-dyn-state p)
      (let ((*dx12-trace* nil) (ar (pr-arena p)) (cmd (pr-cmd p)))
        (setf (gfx-primitive-restart g) 1 (gfx-primitive-restart-index g) #xFFFF)
        (present-emit-dynamic-state p ar cmd g)
        (check "dyn strip-cut: emitted on first draw"
               (trace-count "host_dx12_cmd_ia_set_index_buffer_strip_cut_value") 1)
        (present-emit-dynamic-state p ar cmd g)
        (check "dyn strip-cut: elided when unchanged"
               (trace-count "host_dx12_cmd_ia_set_index_buffer_strip_cut_value") 1)
        (setf (gfx-primitive-restart-index g) #xFFFFFFFF)
        (present-emit-dynamic-state p ar cmd g)
        (check "dyn strip-cut: re-emitted on change"
               (trace-count "host_dx12_cmd_ia_set_index_buffer_strip_cut_value") 2)))

    ;; Strip cut disabled via DX12_OFF -> differentiates PSO key & bakes into Dx12GraphicsPipelineDesc
    (let ((*dx12-reference-features* nil)
          (*dx12-reference-off* (list (dx12-key-hash :dynamic-index-buffer-strip-cut))))
      (setf (gfx-primitive-restart g) 0)
      (let ((k0 (dx12-pipeline-key g)))
        (setf (gfx-primitive-restart g) 1 (gfx-primitive-restart-index g) #xFFFF)
        (let ((k1 (dx12-pipeline-key g)))
          (setf (gfx-primitive-restart-index g) #xFFFFFFFF)
          (let ((k2 (dx12-pipeline-key g)))
            (check "baked strip-cut: disabled vs 0xFFFF distinct PSO keys" (/= k1 k0) t)
            (check "baked strip-cut: 0xFFFF vs 0xFFFFFFFF distinct PSO keys" (/= k2 k1) t)
            (check "baked strip-cut: disabled vs 0xFFFFFFFF distinct PSO keys" (/= k2 k0) t))))
      (present-invalidate-dyn-state p)
      (let ((*dx12-trace* nil) (ar (pr-arena p)) (cmd (pr-cmd p)))
        (present-emit-dynamic-state p ar cmd g)
        (check "baked strip-cut: no IASetIndexBufferStripCutValue emitted"
               (trace-has-p "host_dx12_cmd_ia_set_index_buffer_strip_cut_value") nil))
      ;; Verify Dx12GraphicsPipelineDesc captures ib_strip_cut_value = 2
      (let ((captured 0)
            (ar (pr-arena p))
            (orig (symbol-function 'isa.dx12:host-dx12-create-graphics-pipeline-state)))
        (unwind-protect
             (progn
               (setf (symbol-function 'isa.dx12:host-dx12-create-graphics-pipeline-state)
                     (lambda (dev desc)
                       (declare (ignore dev))
                       (setq captured (dx12-read ar "Dx12GraphicsPipelineDesc" desc :ib-strip-cut-value))
                       1))
               (dx12-emit-graphics-pipeline ar 1 2 g 64 64)
               (dx12a-reset ar))
          (setf (symbol-function 'isa.dx12:host-dx12-create-graphics-pipeline-state) orig))
        (check "baked strip-cut: PSO desc ib_strip_cut_value = 2" captured 2)))

    ;; 3. Independent front & back stencil ref (OPTIONS14 + CommandList8::OMSetFrontAndBackStencilRef)
    (let ((*dx12-reference-features* nil) (*dx12-reference-off* nil))
      (setf (gfx-ref g stencil-face 0 reference) 7
            (gfx-ref g stencil-face 1 reference) 7)
      (let ((k0 (dx12-pipeline-key g)))
        (setf (gfx-ref g stencil-face 1 reference) 42)
        (check "dyn stencil-ref: front!=back same PSO key" (dx12-pipeline-key g) k0))
      (present-invalidate-dyn-state p)
      (let ((*dx12-trace* nil) (ar (pr-arena p)) (cmd (pr-cmd p)))
        (present-emit-dynamic-state p ar cmd g)
        (check "dyn stencil-ref: emits OMSetFrontAndBackStencilRef"
               (trace-count "host_dx12_cmd_om_set_front_and_back_stencil_ref") 1)
        (check "dyn stencil-ref: does not emit legacy OMSetStencilRef"
               (trace-count "host_dx12_cmd_om_set_stencil_ref") 0)
        (present-emit-dynamic-state p ar cmd g)
        (check "dyn stencil-ref: elided when unchanged"
               (trace-count "host_dx12_cmd_om_set_front_and_back_stencil_ref") 1)
        (setf (gfx-ref g stencil-face 1 reference) 99)
        (present-emit-dynamic-state p ar cmd g)
        (check "dyn stencil-ref: re-emits when only back ref changes"
               (trace-count "host_dx12_cmd_om_set_front_and_back_stencil_ref") 2)))

    ;; Stencil ref disabled via DX12_OFF -> falls back cleanly to OMSetStencilRef
    (let ((*dx12-reference-features* nil)
          (*dx12-reference-off* (list (dx12-key-hash :independent-stencil-ref-mask))))
      (present-invalidate-dyn-state p)
      (let ((*dx12-trace* nil) (ar (pr-arena p)) (cmd (pr-cmd p)))
        (present-emit-dynamic-state p ar cmd g)
        (check "fallback stencil-ref: emits OMSetStencilRef"
               (trace-count "host_dx12_cmd_om_set_stencil_ref") 1)
        (check "fallback stencil-ref: no OMSetFrontAndBackStencilRef"
               (trace-count "host_dx12_cmd_om_set_front_and_back_stencil_ref") 0)))

    ;; 4. Depth bounds (OPTIONS2 + CommandList1::OMSetDepthBounds)
    (let ((*dx12-reference-features* nil) (*dx12-reference-off* nil))
      (setf (gfx-depth-bounds-test g) 0 (gfx-depth-bounds-min g) 0.0 (gfx-depth-bounds-max g) 1.0)
      (let ((k0 (dx12-pipeline-key g)))
        (setf (gfx-depth-bounds-test g) 1 (gfx-depth-bounds-min g) 0.2 (gfx-depth-bounds-max g) 0.8)
        (check "dyn depth-bounds: different bounds same PSO key" (dx12-pipeline-key g) k0))
      (present-invalidate-dyn-state p)
      (let ((*dx12-trace* nil) (ar (pr-arena p)) (cmd (pr-cmd p)))
        (present-emit-dynamic-state p ar cmd g)
        (check "dyn depth-bounds: emits OMSetDepthBounds when enabled"
               (trace-count "host_dx12_cmd_om_set_depth_bounds") 1)
        (present-emit-dynamic-state p ar cmd g)
        (check "dyn depth-bounds: elided when unchanged"
               (trace-count "host_dx12_cmd_om_set_depth_bounds") 1)
        (setf (gfx-depth-bounds-min g) 0.1)
        (present-emit-dynamic-state p ar cmd g)
        (check "dyn depth-bounds: re-emits when bounds change"
               (trace-count "host_dx12_cmd_om_set_depth_bounds") 2)
        (setf (gfx-depth-bounds-test g) 0)
        (present-emit-dynamic-state p ar cmd g)
        (check "dyn depth-bounds: resets to [0,1] on 1->0 transition"
               (trace-count "host_dx12_cmd_om_set_depth_bounds") 3)
        (present-emit-dynamic-state p ar cmd g)
        (check "dyn depth-bounds: stays silent when disabled"
               (trace-count "host_dx12_cmd_om_set_depth_bounds") 3)))

    ;; Depth bounds disabled via DX12_OFF -> never emits OMSetDepthBounds
    (let ((*dx12-reference-features* nil)
          (*dx12-reference-off* (list (dx12-key-hash :depth-bounds-test))))
      (setf (gfx-depth-bounds-test g) 1 (gfx-depth-bounds-min g) 0.25 (gfx-depth-bounds-max g) 0.75)
      (present-invalidate-dyn-state p)
      (let ((*dx12-trace* nil) (ar (pr-arena p)) (cmd (pr-cmd p)))
        (present-emit-dynamic-state p ar cmd g)
        (check "disabled depth-bounds: no OMSetDepthBounds emitted"
               (trace-has-p "host_dx12_cmd_om_set_depth_bounds") nil)))

    ;; 5. Root Signature 1.1 and PSO stream capability helpers + DX12_OFF toggles
    (let ((*dx12-reference-features* nil) (*dx12-reference-off* nil))
      (check "cap root-signature-1-1 enabled" (present-cap-root-signature-1-1) 1)
      (check "cap pso-stream enabled" (present-cap-pso-stream) 1))
    (let ((*dx12-reference-features* nil)
          (*dx12-reference-off* (list (dx12-key-hash :root-signature-1-1)
                                      (dx12-key-hash :pso-stream))))
      (check "cap root-signature-1-1 disabled via DX12_OFF" (present-cap-root-signature-1-1) 0)
      (check "cap pso-stream disabled via DX12_OFF" (present-cap-pso-stream) 0))

    ;; 6. Reference model semantics for all 4 host-dx12-cmd-* wrappers
    (let* ((m (make-dx12-model))
           (*dx12-reference-model* m)
           (mg (dx12-model-gfx m)))
      (host-dx12-cmd-om-set-depth-bounds 1 0.125 0.875)
      (host-dx12-cmd-om-set-front-and-back-stencil-ref 1 #x11 #x22)
      (host-dx12-cmd-rs-set-depth-bias 1 -2.0 0.25 -1.5)
      (host-dx12-cmd-ia-set-index-buffer-strip-cut-value 1 2)
      (check "model depth bounds-min" (gfx-depth-bounds-min mg) 0.125)
      (check "model depth bounds-max" (gfx-depth-bounds-max mg) 0.875)
      (check "model stencil front ref" (gfx-ref mg stencil-face 0 reference) #x11)
      (check "model stencil back ref" (gfx-ref mg stencil-face 1 reference) #x22)
      (check "model depth-bias constant" (gfx-depth-bias-constant mg) -2.0)
      (check "model depth-bias clamp" (gfx-depth-bias-clamp mg) 0.25)
      (check "model depth-bias slope" (gfx-depth-bias-slope mg) -1.5)
      (check "model ib-strip-cut-value" (isa.dx12::dx12-model-ib-strip-cut-value m) 2))

    (present-close)))

(dx12-dynamic-state-main)
