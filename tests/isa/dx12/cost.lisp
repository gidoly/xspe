;;;; cost.lisp - verify Direct3D 12 state-change cost model and plan selection.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.dx12)

;; 1. Cost class ordering
(let ((prices (mapcar #'second *dx12-cost-classes*)))
  (assert (equal prices (sort (copy-list prices) #'<)))
  (format t "cost-classes: ~{~A~^ ~}~%"
          (mapcar (lambda (e) (format nil "~A=~D" (first e) (second e))) *dx12-cost-classes*)))

;; 2. Direct command costs & field writers
(format t "cmd-costs: vp=~D root=~D pso=~D bias=~D pass=~D~%"
        (dx12-cost "ID3D12GraphicsCommandList" "RSSetViewports")
        (dx12-cost "ID3D12GraphicsCommandList" "SetGraphicsRootConstantBufferView")
        (dx12-cost "ID3D12GraphicsCommandList" "SetPipelineState")
        (dx12-cost "ID3D12GraphicsCommandList9" "RSSetDepthBias")
        (dx12-cost "ID3D12GraphicsCommandList4" "BeginRenderPass"))

(assert (dx12-pipeline-field-p '(raster cull-mode)))
(assert (not (dx12-pipeline-field-p '(viewport x))))
(assert (member '("ID3D12GraphicsCommandList" "RSSetViewports")
                (dx12-field-writers 'viewport 'x) :test #'equal))

;; 3. State-change plans
(let ((p-dyn (dx12-state-change-plan '((viewport x) (scissor width) (blend-constant r))))
      (p-pso-cached (dx12-state-change-plan '((raster cull-mode) (blend enable))))
      (p-pso-bake (dx12-state-change-plan '((raster cull-mode)) :pipeline-cached nil))
      (p-bias-pso (dx12-state-change-plan '((depth-bias slope))))
      (p-bias-ext (dx12-state-change-plan '((depth-bias slope))
                                          :commands '(("ID3D12GraphicsCommandList9" "RSSetDepthBias"))))
      (p-shader (dx12-state-change-plan '((program prefix))))
      (p-data (dx12-state-change-plan '((alpha-test enable)))))
  (format t "plan-dyn: ~S~%" p-dyn)
  (format t "plan-pso-cached: ~S~%" p-pso-cached)
  (format t "plan-pso-bake: ~S~%" p-pso-bake)
  (format t "plan-bias-pso: ~S~%" p-bias-pso)
  (format t "plan-bias-ext: ~S~%" p-bias-ext)
  (format t "plan-shader: ~S~%" p-shader)
  (format t "plan-data: ~S~%" p-data)
  (assert (< (getf p-dyn :cost) (getf p-pso-cached :cost)))
  (assert (< (getf p-pso-cached :cost) (getf p-pso-bake :cost)))
  (assert (equal (getf p-bias-pso :steps) '(:pipeline)))
  (assert (equal (getf p-bias-ext :steps) '(:commands))))

;; 4. core:gfx op plans (draw, clear, indirect, format ops)
(format t "op-draw-direct: ~S~%" (dx12-op-plan 'draw :kind (gfx-code draw-kind direct)))
(format t "op-draw-indexed: ~S~%" (dx12-op-plan 'draw :kind (gfx-code draw-kind indexed)))
(format t "op-clear-color: ~S~%" (dx12-op-plan 'clear :aspects 1))
(format t "op-clear-depth: ~S~%" (dx12-op-plan 'clear :aspects 2))
(format t "op-indirect: ~S~%" (dx12-op-plan 'draw-indirect :kind (gfx-code draw-kind indirect)))
(let ((fmt-plan (dx12-op-plan 'texel #x13000)))
  (format t "op-texel-a8b8g8r8: host=~A~%" (getf (getf fmt-plan :plan) :host)))

;; 5. dx12-op-case & dx12-on toggling
(defun test-op-case-draw ()
  (dx12-op-case draw (:kind (gfx-code draw-kind indexed))
    (("ID3D12GraphicsCommandList" "DrawIndexedInstanced") :indexed)
    (t :fallback)))

(assert (eq (test-op-case-draw) :indexed))
(let ((h (dx12-key-hash "ID3D12GraphicsCommandList9::RSSetDepthBias")))
  (assert (= (dx12-on "ID3D12GraphicsCommandList9::RSSetDepthBias") 1))
  (let ((*dx12-reference-off* (list h)))
    (assert (= (dx12-on "ID3D12GraphicsCommandList9::RSSetDepthBias") 0))))

(let ((*dx12-cost-hook* (lambda (iface method cls def)
                          (declare (ignore iface method cls))
                          (* def 3))))
  (assert (= (dx12-cost "ID3D12GraphicsCommandList" "RSSetViewports") 3))
  (format t "hook-cost: ~D~%" (dx12-cost "ID3D12GraphicsCommandList" "RSSetViewports")))
