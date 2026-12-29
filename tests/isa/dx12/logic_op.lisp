;;;; logic_op.lisp - unit tests for core:gfx logic-op normalization and DX12
;;;; BlendState/LogicOpEmit sanitization (D3D12 CreateBlendState id=403 guard).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.dx12)

;; 1. core:gfx canonical hash: COPY logic-op enabled hashes identically to logic-op disabled
(let ((g0 (make-gfx))
      (g1 (make-gfx)))
  (let ((gfx g0))
    (setf (gs color-target count) 1
          (gs color-target 0 format) (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")
          (gs blend count) 1
          (gs blend 0 enable) 1
          (gs logic-op enable) 0
          (gs logic-op op) (gfx-code logic-op copy)))
  (let ((gfx g1))
    (setf (gs color-target count) 1
          (gs color-target 0 format) (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")
          (gs blend count) 1
          (gs blend 0 enable) 1
          (gs logic-op enable) 1
          (gs logic-op op) (gfx-code logic-op copy)))
  (unless (= (core::gfx-effective-logic-op-enable g1) 0)
    (error "dx12_logic_op: expected COPY effective-logic-op-enable=0"))
  (unless (= (gfx-hash-graphics-pipeline g0 4 1) (gfx-hash-graphics-pipeline g1 4 1))
    (error "dx12_logic_op: COPY logic-op hash diverged from disabled")))

;; 2. COPY logic-op + BlendEnable + IndependentBlend -> LogicOpEnable suppressed, Blend kept
(let ((a (make-dx12-arena))
      (g (make-gfx))
      (cap-indep -1) (cap-blend0 -1) (cap-logic0 -1) (cap-blend1 -1) (cap-logic1 -1))
  (dx12a-init a)
  (let ((gfx g))
    (setf (gs color-target count) 2
          (gs color-target 0 format) (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")
          (gs color-target 1 format) (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")
          (gs blend count) 2
          (gs blend 0 enable) 1 (gs blend 0 write-enable) 1 (gs blend 0 write-mask) #xF
          (gs blend 1 enable) 1 (gs blend 1 write-enable) 1 (gs blend 1 write-mask) #xF
          (gs logic-op enable) 1
          (gs logic-op op) (gfx-code logic-op copy)
          (gs primitive topology) (gfx-code topology triangle-list)))
  (let ((*dx12-reference-model* nil)
        (orig (symbol-function 'host-dx12-create-graphics-pipeline-state)))
    (unwind-protect
         (progn
           (setf (symbol-function 'host-dx12-create-graphics-pipeline-state)
                 (lambda (dev desc)
                   (declare (ignore dev))
                   (let* ((rt-base (+ desc (dx12-offsetof "Dx12GraphicsPipelineDesc" "rt_blend")))
                          (rb0 (dx12-elt "Dx12RtBlendDesc" rt-base 0))
                          (rb1 (dx12-elt "Dx12RtBlendDesc" rt-base 1)))
                     (setq cap-indep (dx12-read a "Dx12GraphicsPipelineDesc" desc :independent-blend)
                           cap-blend0 (dx12-read a "Dx12RtBlendDesc" rb0 :blend-enable)
                           cap-logic0 (dx12-read a "Dx12RtBlendDesc" rb0 :logic-op-enable)
                           cap-blend1 (dx12-read a "Dx12RtBlendDesc" rb1 :blend-enable)
                           cap-logic1 (dx12-read a "Dx12RtBlendDesc" rb1 :logic-op-enable)))
                   1))
           (dx12-emit-graphics-pipeline a 1 2 g 64 64))
      (setf (symbol-function 'host-dx12-create-graphics-pipeline-state) orig)))
  (unless (and (= cap-indep 1) (= cap-blend0 1) (= cap-logic0 0) (= cap-blend1 1) (= cap-logic1 0))
    (error "dx12_logic_op: COPY+Blend got indep=~D b0=~D l0=~D b1=~D l1=~D"
           cap-indep cap-blend0 cap-logic0 cap-blend1 cap-logic1)))

;; 3. Non-COPY (XOR) logic-op + BlendEnable + IndependentBlend -> IndependentBlend=0, Blend=0, RT0 carries XOR
(let ((a (make-dx12-arena))
      (g (make-gfx))
      (cap-indep -1) (cap-blend0 -1) (cap-logic0 -1) (cap-op0 -1) (cap-blend1 -1) (cap-logic1 -1))
  (dx12a-init a)
  (let ((gfx g))
    (setf (gs color-target count) 2
          (gs color-target 0 format) (dx12-value "DXGI_FORMAT_R8G8B8A8_UINT")
          (gs color-target 1 format) (dx12-value "DXGI_FORMAT_R8G8B8A8_UINT")
          (gs blend count) 2
          (gs blend 0 enable) 1 (gs blend 0 write-enable) 1 (gs blend 0 write-mask) #xF
          (gs blend 1 enable) 1 (gs blend 1 write-enable) 1 (gs blend 1 write-mask) #xF
          (gs logic-op enable) 1
          (gs logic-op op) (gfx-code logic-op xor)
          (gs primitive topology) (gfx-code topology triangle-list)))
  (let ((*dx12-reference-model* nil)
        (orig (symbol-function 'host-dx12-create-graphics-pipeline-state)))
    (unwind-protect
         (progn
           (setf (symbol-function 'host-dx12-create-graphics-pipeline-state)
                 (lambda (dev desc)
                   (declare (ignore dev))
                   (let* ((rt-base (+ desc (dx12-offsetof "Dx12GraphicsPipelineDesc" "rt_blend")))
                          (rb0 (dx12-elt "Dx12RtBlendDesc" rt-base 0))
                          (rb1 (dx12-elt "Dx12RtBlendDesc" rt-base 1)))
                     (setq cap-indep (dx12-read a "Dx12GraphicsPipelineDesc" desc :independent-blend)
                           cap-blend0 (dx12-read a "Dx12RtBlendDesc" rb0 :blend-enable)
                           cap-logic0 (dx12-read a "Dx12RtBlendDesc" rb0 :logic-op-enable)
                           cap-op0 (dx12-read a "Dx12RtBlendDesc" rb0 :logic-op)
                           cap-blend1 (dx12-read a "Dx12RtBlendDesc" rb1 :blend-enable)
                           cap-logic1 (dx12-read a "Dx12RtBlendDesc" rb1 :logic-op-enable)))
                   1))
           (dx12-emit-graphics-pipeline a 1 2 g 64 64))
      (setf (symbol-function 'host-dx12-create-graphics-pipeline-state) orig)))
  (unless (and (= cap-indep 0) (= cap-blend0 0) (= cap-logic0 1)
               (= cap-op0 (dx12-value "D3D12_LOGIC_OP_XOR"))
               (= cap-blend1 0) (= cap-logic1 0))
    (error "dx12_logic_op: XOR+Blend got indep=~D b0=~D l0=~D op0=~D b1=~D l1=~D"
           cap-indep cap-blend0 cap-logic0 cap-op0 cap-blend1 cap-logic1)))

(format t "dx12_logic_op: ok~%")
