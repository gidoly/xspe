;;;; features.lisp - verify D3D12 hardware capability key table, DX12_OFF precedence, and pass-host probe wiring.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.dx12)

(setq *print-pretty* nil)

;; 1. Canonical capability key table has unique 32-bit FNV-1a hashes and matches dx12-capability-hash-known-p
(let ((seen (make-hash-table :test #'eql)))
  (assert (>= (length *dx12-capability-keys*) 50))
  (dolist (k *dx12-capability-keys*)
    (let ((h (dx12-key-hash k)))
      (assert (dx12-capability-hash-known-p h))
      (assert (not (gethash h seen)) nil "FNV-1a hash collision on DX12 capability key ~S (0x~8,'0X)" k h)
      (setf (gethash h seen) k)))
  (assert (not (dx12-capability-hash-known-p (dx12-key-hash "unmapped-baseline-command"))))
  (format t "dx12-capability-keys: ~D unique hashes~%" (length *dx12-capability-keys*)))

;; 2. *dx12-reference-features* and *dx12-reference-off* (DX12_OFF override precedence)
(let ((*dx12-reference-features* '(:wave-ops :enhanced-barriers :gpu-upload-heap
                                   :unrestricted-copy-pitch
                                   "ID3D12GraphicsCommandList9::RSSetDepthBias"))
      (*dx12-reference-off* nil))
  (assert (= (dx12-on :wave-ops) 1))
  (assert (= (dx12-on :enhanced-barriers) 1))
  (assert (= (dx12-on :gpu-upload-heap) 1))
  (assert (= (dx12-on :mesh-shader-tier1) 0))
  (assert (= (dx12-on :uma) 0))
  (assert (= (dx12-on "ID3D12GraphicsCommandList9::RSSetDepthBias") 1))
  (assert (= (dx12-on "ID3D12GraphicsCommandList7::Barrier") 0))
  ;; Unknown/baseline key remains enabled
  (assert (= (dx12-on "unmapped-baseline-command") 1))
  ;; DX12_OFF overrides probed hardware capability
  (let ((*dx12-reference-off* (list (dx12-key-hash :gpu-upload-heap)
                                    (dx12-key-hash "ID3D12GraphicsCommandList9::RSSetDepthBias"))))
    (assert (= (dx12-on :gpu-upload-heap) 0))
    (assert (= (dx12-on "ID3D12GraphicsCommandList9::RSSetDepthBias") 0))
    (assert (= (dx12-on :wave-ops) 1)))
  ;; :none disables all probed capabilities while keeping baseline keys enabled
  (let ((*dx12-reference-features* :none))
    (assert (= (dx12-on :wave-ops) 0))
    (assert (= (dx12-on :enhanced-barriers) 0))
    (assert (= (dx12-on "unmapped-baseline-command") 1))))

;; 3. dx12-probe-host-features -> dx12-derive-pass-host-props
(let* ((probe-base (let ((*dx12-reference-features* :none))
                     (dx12-probe-host-features)))
       (probe-fast (let ((*dx12-reference-features* '(:gpu-upload-heap :unrestricted-copy-pitch)))
                     (dx12-probe-host-features)))
       (probe-uma  (let ((*dx12-reference-features* '(:uma :cc-uma)))
                     (dx12-probe-host-features)))
       (h-base (dx12-derive-pass-host-props :gpu-model 'isa.spirv::generic-gpu
                                            :cpu-model 'core::generic-cpu
                                            :gpu-probe probe-base))
       (h-fast (dx12-derive-pass-host-props :gpu-model 'isa.spirv::generic-gpu
                                            :cpu-model 'core::generic-cpu
                                            :gpu-probe probe-fast))
       (h-uma  (dx12-derive-pass-host-props :gpu-model 'isa.spirv::generic-gpu
                                            :cpu-model 'core::generic-cpu
                                            :gpu-probe probe-uma))
       (h2d-base (getf (first (getf h-base :transfers)) :launch))
       (h2d-fast (getf (first (getf h-fast :transfers)) :launch))
       (copy-base (getf (cdr (assoc :copy (getf h-base :engines))) :base-cost))
       (copy-fast (getf (cdr (assoc :copy (getf h-fast :engines))) :base-cost)))
  (assert (getf probe-fast :gpu-upload-heap))
  (assert (getf probe-fast :unrestricted-copy-pitch))
  (assert (not (getf probe-fast :uma)))
  (assert (getf probe-uma :uma))
  (assert (getf probe-uma :cc-uma))
  ;; GPUUploadHeapSupported cuts host->device launch latency without eliminating PCIe transfer
  (assert (and (integerp h2d-base) (integerp h2d-fast) (< h2d-fast h2d-base)))
  ;; UnrestrictedBufferTextureCopyPitchSupported reduces copy base overhead
  (assert (and (integerp copy-base) (integerp copy-fast) (< copy-fast copy-base)))
  ;; UMA eliminates host<->device transfers and puts GPU engines in :host memory
  (assert (null (getf h-uma :transfers)))
  (assert (eq (getf (cdr (assoc :graphics (getf h-uma :engines))) :memory) :host))
  (format t "pass-host probes: h2d-launch=~D->~D copy-base=~D->~D uma-xfer=~D~%"
          h2d-base h2d-fast copy-base copy-fast (length (getf h-uma :transfers))))
