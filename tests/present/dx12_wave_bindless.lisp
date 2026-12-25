;;;; dx12_wave_bindless.lisp - verify DX12 wave-size-32, bindless dynamic-resources,
;;;; VP/RT array index without GS, and SetPredication capability keys, DX12_OFF overrides,
;;;; and dx12-emit-set-predication reference semantics.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun dx12-wave-bindless-main ()
  ;; 1. New canonical capability keys are registered and have unique FNV-1a hashes
  (dolist (k '(:wave-size-32 :dynamic-resources :vp-rt-array-index-no-gs
               :set-predication "ID3D12GraphicsCommandList::SetPredication"))
    (check (format nil "known capability key ~S" k)
           (dx12-capability-hash-known-p (dx12-key-hash k))
           t))

  ;; 2. Default reference host enables all new capabilities + wave lane getters
  (let ((*dx12-reference-features* nil)
        (*dx12-reference-off* nil))
    (check "cap wave-size-32 default on" (present-cap-wave-size-32) 1)
    (check "cap dynamic-resources default on" (present-cap-dynamic-resources) 1)
    (check "cap vp-rt-array-index-no-gs default on" (present-cap-vp-rt-array-index-no-gs) 1)
    (check "cap set-predication default on" (present-cap-set-predication) 1)
    (check "wave-lane-count-min default 32" (host-dx12-wave-lane-count-min) 32)
    (check "wave-lane-count-max default 32" (host-dx12-wave-lane-count-max) 32)
    (let ((probe (dx12-probe-host-features)))
      (check "probe :wave-size-32" (getf probe :wave-size-32) t)
      (check "probe :dynamic-resources" (getf probe :dynamic-resources) t)
      (check "probe :vp-rt-array-index-no-gs" (getf probe :vp-rt-array-index-no-gs) t)
      (check "probe :set-predication" (getf probe :set-predication) t)
      (check "probe :native-16bit-shader-ops" (getf probe :native-16bit-shader-ops) t)
      (check "probe :int64-shader-ops" (getf probe :int64-shader-ops) t)
      (check "probe :atomic-int64-typed-resource" (getf probe :atomic-int64-typed-resource) t)
      (check "probe :atomic-int64-group-shared" (getf probe :atomic-int64-group-shared) t)))

  ;; 3. :none disables all probed capabilities and zeros wave lane getters
  (let ((*dx12-reference-features* :none)
        (*dx12-reference-off* nil))
    (check "cap wave-size-32 :none off" (present-cap-wave-size-32) 0)
    (check "cap dynamic-resources :none off" (present-cap-dynamic-resources) 0)
    (check "cap vp-rt-array-index-no-gs :none off" (present-cap-vp-rt-array-index-no-gs) 0)
    (check "cap set-predication :none off" (present-cap-set-predication) 0)
    (check "wave-lane-count-min :none 0" (host-dx12-wave-lane-count-min) 0)
    (check "wave-lane-count-max :none 0" (host-dx12-wave-lane-count-max) 0))

  ;; 4. DX12_OFF per-key and command-name override precedence
  (let ((*dx12-reference-features* nil))
    (let ((*dx12-reference-off* (list (dx12-key-hash :wave-size-32))))
      (check "DX12_OFF disables wave-size-32" (present-cap-wave-size-32) 0)
      (check "DX12_OFF wave-size-32 leaves dynamic-resources on" (present-cap-dynamic-resources) 1))
    (let ((*dx12-reference-off* (list (dx12-key-hash :dynamic-resources))))
      (check "DX12_OFF disables dynamic-resources" (present-cap-dynamic-resources) 0))
    (let ((*dx12-reference-off* (list (dx12-key-hash :vp-rt-array-index-no-gs))))
      (check "DX12_OFF disables vp-rt-array-index-no-gs" (present-cap-vp-rt-array-index-no-gs) 0))
    (let ((*dx12-reference-off* (list (dx12-key-hash :set-predication))))
      (check "DX12_OFF key disables set-predication" (present-cap-set-predication) 0))
    (let ((*dx12-reference-off* (list (dx12-key-hash "ID3D12GraphicsCommandList::SetPredication"))))
      (check "DX12_OFF cmd disables set-predication" (present-cap-set-predication) 0))
    (let ((*dx12-reference-off* (list (dx12-key-hash :wave-ops))))
      (check "DX12_OFF wave-ops zeros lane-min" (host-dx12-wave-lane-count-min) 0)
      (check "DX12_OFF wave-ops zeros lane-max" (host-dx12-wave-lane-count-max) 0)))

  ;; 5. dx12-emit-set-predication updates reference model, clears on buffer=0, and honors DX12_OFF
  (let* ((m (make-dx12-model))
         (*dx12-reference-model* m)
         (*dx12-reference-features* nil)
         (*dx12-reference-off* nil)
         (*dx12-trace* nil))
    (dx12-emit-set-predication #x100 #xBEEF0000 16 1)
    (check "emit set-predication buffer" (dx12-model-predication-buffer m) #xBEEF0000)
    (check "emit set-predication offset" (dx12-model-predication-offset m) 16)
    (check "emit set-predication op" (dx12-model-predication-op m) 1)
    (check "emit set-predication trace count 1" (length *dx12-trace*) 1)
    (dx12-emit-set-predication #x100 0 64 1)
    (check "emit set-predication clear buffer" (dx12-model-predication-buffer m) 0)
    (check "emit set-predication clear offset normalized" (dx12-model-predication-offset m) 0)
    (check "emit set-predication clear op normalized" (dx12-model-predication-op m) 0)
    (check "emit set-predication trace count 2" (length *dx12-trace*) 2)
    (let ((*dx12-reference-off* (list (dx12-key-hash "ID3D12GraphicsCommandList::SetPredication"))))
      (dx12-emit-set-predication #x100 #xCAFE0000 8 0)
      (check "DX12_OFF gates set-predication model" (dx12-model-predication-buffer m) 0)
      (check "DX12_OFF gates set-predication trace" (length *dx12-trace*) 2)))

  (format t "dx12-wave-bindless-ok~%"))

(dx12-wave-bindless-main)
