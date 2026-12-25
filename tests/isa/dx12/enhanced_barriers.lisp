;;;; enhanced_barriers.lisp - verify DX12 Enhanced Barriers command cost and pass-host barrier pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.dx12)

(setq *print-pretty* nil)

;; 1. ID3D12GraphicsCommandList7::Barrier has lower :cost than legacy ID3D12GraphicsCommandList::ResourceBarrier
(let ((legacy-cost (dx12-cost "ID3D12GraphicsCommandList" "ResourceBarrier"))
      (enhanced-cost (dx12-cost "ID3D12GraphicsCommandList7" "Barrier")))
  (assert (< enhanced-cost legacy-cost))
  (format t "cmd-cost: legacy=~D enhanced=~D~%" legacy-cost enhanced-cost))

;; 2. Under model-derived cost hook (ad102), Barrier remains strictly cheaper than ResourceBarrier
(let ((*dx12-cost-hook* (dx12-cost-hook-from-model 'isa.spirv::ad102)))
  (let ((legacy-cost (dx12-cost "ID3D12GraphicsCommandList" "ResourceBarrier"))
        (enhanced-cost (dx12-cost "ID3D12GraphicsCommandList7" "Barrier")))
    (assert (< enhanced-cost legacy-cost))
    (format t "hook-cost: legacy=~D enhanced=~D~%" legacy-cost enhanced-cost)))

;; 3. dx12-derive-pass-host-props prices per-scope barriers cheaper when :enhanced-barriers is probed true
(flet ((barrier-cost (host name)
         (getf (cdr (assoc name (getf host :barriers))) :cost)))
  (let* ((probe-legacy (let ((*dx12-reference-features* :none))
                         (dx12-probe-host-features)))
         (probe-enh    (let ((*dx12-reference-features* '(:enhanced-barriers)))
                         (dx12-probe-host-features)))
         (probe-off    (let ((*dx12-reference-features* '(:enhanced-barriers))
                             (*dx12-reference-off* (list (dx12-key-hash :enhanced-barriers))))
                         (dx12-probe-host-features)))
         (h-legacy (dx12-derive-pass-host-props :gpu-model 'isa.spirv::generic-gpu
                                                :cpu-model 'core::generic-cpu
                                                :gpu-probe probe-legacy))
         (h-enh    (dx12-derive-pass-host-props :gpu-model 'isa.spirv::generic-gpu
                                                :cpu-model 'core::generic-cpu
                                                :gpu-probe probe-enh))
         (h-off    (dx12-derive-pass-host-props :gpu-model 'isa.spirv::generic-gpu
                                                :cpu-model 'core::generic-cpu
                                                :gpu-probe probe-off)))
    (assert (not (getf probe-legacy :enhanced-barriers)))
    (assert (getf probe-enh :enhanced-barriers))
    (assert (not (getf probe-off :enhanced-barriers)))
    (dolist (b '(:dx12-barrier-color :dx12-barrier-depth :dx12-barrier-tex
                 :dx12-barrier-uav :dx12-barrier-vertex :dx12-barrier-transfer
                 :dx12-barrier-host :dx12-barrier-color-tex :dx12-barrier-depth-tex))
      (let ((c-leg (barrier-cost h-legacy b))
            (c-enh (barrier-cost h-enh b))
            (c-off (barrier-cost h-off b)))
        (assert (and (integerp c-leg) (integerp c-enh) (< c-enh c-leg)))
        (assert (= c-off c-leg))))
    ;; Full all->all barrier stays at full flush cost
    (assert (= (barrier-cost h-enh :dx12-barrier-all)
               (barrier-cost h-legacy :dx12-barrier-all)))
    (format t "pass-host barriers: color=~D->~D tex=~D->~D uav=~D->~D all=~D->~D~%"
            (barrier-cost h-legacy :dx12-barrier-color)
            (barrier-cost h-enh :dx12-barrier-color)
            (barrier-cost h-legacy :dx12-barrier-tex)
            (barrier-cost h-enh :dx12-barrier-tex)
            (barrier-cost h-legacy :dx12-barrier-uav)
            (barrier-cost h-enh :dx12-barrier-uav)
            (barrier-cost h-legacy :dx12-barrier-all)
            (barrier-cost h-enh :dx12-barrier-all))))

;; 4. Host command wrappers are exported and trace cleanly
(let ((*dx12-trace* nil))
  (host-dx12-cmd-barrier-global 1 #x1000 #x1000 #x10 #x10)
  (host-dx12-cmd-barrier-buffer 1 2 #x200 #x1000 #x800 #x80 0 #xFFFFFFFFFFFFFFFF)
  (host-dx12-cmd-barrier-texture 1 3 #x40 #x10 #x8 #x80 2 6 #xFFFFFFFF 0 0 0 0 0 0)
  (assert (= (length *dx12-trace*) 3))
  (format t "trace-barriers: ~D~%" (length *dx12-trace*)))
