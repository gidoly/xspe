;;;; render_passes.lisp - verify DX12 render-pass cost pricing, passplan folding, and emitter round-trip.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.dx12)

(setq *print-pretty* nil)

;; 1. dx12-derive-pass-host-props with :render-passes-tier 0 vs 1 vs 2 and :render-passes nil/t
(let* ((h0 (dx12-derive-pass-host-props :gpu-model 'isa.spirv::generic-gpu
                                        :cpu-model 'core::generic-cpu
                                        :render-passes-tier 0))
       (h1 (dx12-derive-pass-host-props :gpu-model 'isa.spirv::generic-gpu
                                        :cpu-model 'core::generic-cpu
                                        :render-passes-tier 1))
       (h2 (dx12-derive-pass-host-props :gpu-model 'isa.spirv::generic-gpu
                                        :cpu-model 'core::generic-cpu
                                        :render-passes-tier 2))
       (h2-off (dx12-derive-pass-host-props :gpu-model 'isa.spirv::generic-gpu
                                            :cpu-model 'core::generic-cpu
                                            :render-passes-tier 2
                                            :render-passes nil))
       (h-on (dx12-derive-pass-host-props :gpu-model 'isa.spirv::generic-gpu
                                          :cpu-model 'core::generic-cpu
                                          :render-passes t))
       (pc0 (getf h0 :pass-cost))
       (pc1 (getf h1 :pass-cost))
       (pc2 (getf h2 :pass-cost))
       (pc2-off (getf h2-off :pass-cost))
       (pc-on (getf h-on :pass-cost)))
  ;; Tier 0: full RAM load/store on discard, base clear cost
  (assert (> (getf pc0 :load-discard) 0))
  (assert (> (getf pc0 :store-discard) 0))
  (assert (= (getf pc0 :load-discard) (getf pc0 :load-ram)))
  (assert (= (getf pc0 :store-discard) (getf pc0 :store-ram)))
  ;; Tier 1: zero-cost discard, cheaper folded :load-clear
  (assert (= (getf pc1 :load-discard) 0))
  (assert (= (getf pc1 :store-discard) 0))
  (assert (< (getf pc1 :load-clear) (getf pc0 :load-clear)))
  ;; Tier 2: zero-cost discard, cheapest folded :load-clear
  (assert (= (getf pc2 :load-discard) 0))
  (assert (= (getf pc2 :store-discard) 0))
  (assert (<= (getf pc2 :load-clear) (getf pc1 :load-clear)))
  (assert (< (getf pc2 :load-clear) (getf pc0 :load-clear)))
  ;; :render-passes nil (DX12_OFF="render-passes") reverts to Tier 0 pricing even on Tier 2
  (assert (= (getf pc2-off :load-clear) (getf pc0 :load-clear)))
  (assert (= (getf pc2-off :load-discard) (getf pc0 :load-discard)))
  (assert (= (getf pc2-off :store-discard) (getf pc0 :store-discard)))
  ;; Explicit :render-passes t enables folded clear & zero-cost discard
  (assert (= (getf pc-on :load-discard) 0))
  (assert (= (getf pc-on :store-discard) 0))
  (assert (< (getf pc-on :load-clear) (getf pc0 :load-clear)))
  (format t "render-pass pricing: t0=(clear:~D ld:~D sd:~D) t1=(clear:~D ld:~D sd:~D) t2=(clear:~D ld:~D sd:~D)~%"
          (getf pc0 :load-clear) (getf pc0 :load-discard) (getf pc0 :store-discard)
          (getf pc1 :load-clear) (getf pc1 :load-discard) (getf pc1 :store-discard)
          (getf pc2 :load-clear) (getf pc2 :load-discard) (getf pc2 :store-discard)))

;; 2. dx12-probe-host-features -> dx12-derive-pass-host-props tier detection & DX12_OFF
(let* ((p0 (let ((*dx12-reference-features* :none) (*dx12-reference-off* nil))
             (dx12-probe-host-features)))
       (p1 (let ((*dx12-reference-features* '(:render-passes-tier1)) (*dx12-reference-off* nil))
             (dx12-probe-host-features)))
       (p2 (let ((*dx12-reference-features* '(:render-passes-tier1 :render-passes-tier2))
                 (*dx12-reference-off* nil))
             (dx12-probe-host-features)))
       (p2-off (let ((*dx12-reference-features* '(:render-passes-tier1 :render-passes-tier2))
                     (*dx12-reference-off* (list (dx12-key-hash :render-passes))))
                 (dx12-probe-host-features)))
       (pc0 (getf (dx12-derive-pass-host-props :gpu-model 'isa.spirv::generic-gpu
                                               :cpu-model 'core::generic-cpu
                                               :gpu-probe p0) :pass-cost))
       (pc1 (getf (dx12-derive-pass-host-props :gpu-model 'isa.spirv::generic-gpu
                                               :cpu-model 'core::generic-cpu
                                               :gpu-probe p1) :pass-cost))
       (pc2 (getf (dx12-derive-pass-host-props :gpu-model 'isa.spirv::generic-gpu
                                               :cpu-model 'core::generic-cpu
                                               :gpu-probe p2) :pass-cost))
       (pc2-off (getf (dx12-derive-pass-host-props :gpu-model 'isa.spirv::generic-gpu
                                                   :cpu-model 'core::generic-cpu
                                                   :gpu-probe p2-off) :pass-cost)))
  (assert (= (getf p0 :render-passes-tier) 0))
  (assert (= (getf p1 :render-passes-tier) 1))
  (assert (= (getf p2 :render-passes-tier) 2))
  (assert (null (getf p2-off :render-passes)))
  (assert (> (getf pc0 :load-discard) 0))
  (assert (= (getf pc1 :load-discard) 0))
  (assert (= (getf pc2 :load-discard) 0))
  (assert (< (getf pc2 :load-clear) (getf pc0 :load-clear)))
  (assert (> (getf pc2-off :load-discard) 0)))

;; 3. passplan-solve + passplan-verify folds clears & skips dead stores on Tier 1/2 host
(dx12-register-calibrated-pass-host :dx12-rp-tier2
  :gpu-model 'isa.spirv::generic-gpu :cpu-model 'core::generic-cpu
  :render-passes-tier 2)
(let* ((ops (list (core:gfx->pass-op 'clear :id 1 :targets '(:fb) :depth :db :label "clr")
                  (core:gfx->pass-op 'draw :id 2 :targets '(:fb) :depth :db
                                     :items 500000 :bytes 65536 :label "drw")))
       (plan (core:passplan-solve :dx12-rp-tier2 ops :live-outs '(:fb)))
       (v (core:passplan-verify ops plan :live-outs '(:fb)))
       (rp (find :render-pass (getf plan :steps) :key (lambda (s) (getf s :kind))))
       (fb-att (and rp (find :fb (getf rp :attachments) :key (lambda (a) (getf a :res)))))
       (db-att (and rp (find :db (getf rp :attachments) :key (lambda (a) (getf a :res))))))
  (assert (eq (car v) :ok))
  (assert rp)
  (assert (member 1 (getf rp :folded-clear-ids)))
  (assert (eq (getf fb-att :load-op) :load-clear))
  (assert (eq (getf fb-att :store-op) :store-ram))
  (assert (eq (getf db-att :load-op) :load-clear))
  (assert (eq (getf db-att :store-op) :store-dont-care))
  (format t "passplan-rp: folded=~S fb=~(~A/~A~) db=~(~A/~A~)~%"
          (getf rp :folded-clear-ids)
          (getf fb-att :load-op) (getf fb-att :store-op)
          (getf db-att :load-op) (getf db-att :store-op)))

;; 4. dx12-emit-begin-render-pass / dx12-emit-end-render-pass reference model round-trip
(let* ((m (make-dx12-model))
       (a (dx12-model-arena m))
       (g (make-gfx)))
  (dx12a-init a)
  (dx12-alloc a "uint64_t") ; reserve offset 0 so non-NULL arena pointers are non-zero in reference model
  (setf (gfx-color-target-count g) 1
        (gfx-ref g attachment 0 view) #xCAFE0001
        (gfx-ref g color-target 0 format) (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")
        (gfx-depth-attachment-view g) #xBEEF0002
        (gfx-depth-target-format g) (dx12-value "DXGI_FORMAT_D24_UNORM_S8_UINT"))
  (let ((*dx12-reference-model* m)
        (*dx12-trace* (list :start)))
    (dx12-emit-begin-render-pass a #x100 g 2 1 0.0 0.25 0.0 1.0 2 0 1.0 0 0)
    (assert (dx12-model-render-pass-active m))
    (assert (= (dx12-model-rtv-count m) 1))
    (assert (= (aref (dx12-model-rtvs m) 0) #xCAFE0001))
    (assert (= (dx12-model-dsv m) #xBEEF0002))
    (assert (= (gfx-pass-active (dx12-model-gfx m)) 1))
    (dx12-emit-end-render-pass #x100)
    (assert (null (dx12-model-render-pass-active m)))
    (assert (= (gfx-pass-active (dx12-model-gfx m)) 0))
    (assert (assoc "host_dx12_cmd_begin_render_pass" *dx12-trace* :test #'string=))
    (assert (assoc "host_dx12_cmd_end_render_pass" *dx12-trace* :test #'string=))
    (format t "emit-rp ok~%")))
