;;;; cost_binding_async.lisp - verify DX12 root-CBV vs CBV-table plan and async COPY/COMPUTE passplan.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.dx12)

(setq *print-pretty* nil)

;; 1. dx12-binding-plan promotes high-churn CB banks into root CBVs within 64-DWORD budget
(let ((banks (append
              (loop for i below 16 collect (list :id i :bytes 256 :churn 100))
              (loop for i from 16 below 40 collect (list :id i :bytes 256 :churn 4)))))
  (dolist (m '(isa.spirv::ad102 isa.spirv::generic-gpu))
    (let ((plan (dx12-binding-plan banks :model m)))
      (assert (<= (getf plan :used-dwords) 64))
      (assert (= (getf plan :budget) 64))
      (assert (= (getf plan :root-cbv-count) 31))
      (assert (= (getf plan :table-count) 9))
      (assert (= (getf plan :used-dwords) 63))
      (assert (< (getf plan :total-cost-ps) (getf plan :table-cost-ps)))
      ;; Every high-churn bank (id 0..15) must be promoted to :root-cbv
      (dotimes (i 16)
        (let ((a (find i (getf plan :assignments) :key (lambda (x) (getf x :id)))))
          (assert (eq (getf a :tier) :root-cbv))
          (assert (= (getf a :dwords) 2))))
      (format t "bind ~(~A~): used=~D/64 root-cbv=~D table=~D saved-ps=~D~%"
              m (getf plan :used-dwords) (getf plan :root-cbv-count) (getf plan :table-count)
              (- (getf plan :table-cost-ps) (getf plan :total-cost-ps))))))

;; 2. Root 32-bit constants vs root CBV vs tight budget spill
(let* ((banks '((:id 0 :bytes 4 :churn 200)
                (:id 1 :bytes 256 :churn 150)
                (:id 2 :bytes 256 :churn 100)
                (:id 3 :bytes 256 :churn 10)
                (:id 4 :bytes 256 :churn 5)))
       (p-tight (dx12-binding-plan banks :model 'isa.spirv::generic-gpu :budget 8 :reserved-dwords 2)))
  (assert (<= (getf p-tight :used-dwords) 8))
  (assert (= (getf p-tight :root-const-count) 1))
  (assert (> (getf p-tight :table-count) 0))
  (assert (< (getf p-tight :total-cost-ps) (getf p-tight :table-cost-ps)))
  (format t "tight: used=~D/8 root-const=~D root-cbv=~D table=~D~%"
          (getf p-tight :used-dwords) (getf p-tight :root-const-count)
          (getf p-tight :root-cbv-count) (getf p-tight :table-count)))

;; 3. DX12 pass-host async COPY / COMPUTE queue edges & cross-queue fence sync
(let* ((h (core:passplan-host :dx12))
       (g (cdr (assoc :graphics (getf h :engines))))
       (c (cdr (assoc :compute (getf h :engines))))
       (cp (cdr (assoc :copy (getf h :engines)))))
  (assert (member :compute (getf g :async-with)))
  (assert (member :copy (getf g :async-with)))
  (assert (member :graphics (getf c :async-with)))
  (assert (member :copy (getf c :async-with)))
  (assert (member :graphics (getf cp :async-with)))
  (assert (member :compute (getf cp :async-with)))
  (assert (find :dx12-fence-sync (getf h :barriers) :key (lambda (b) (getf b :name))))
  (format t "dx12-host: g-async=~S c-async=~S cp-async=~S~%"
          (getf g :async-with) (getf c :async-with) (getf cp :async-with)))

;; 4. Calibrated DX12 pass-host derivation (discrete ad102 vs UMA) + async DAG overlap
(dx12-register-calibrated-pass-host :cal-dx12-ad102
  :gpu-model 'isa.spirv::ad102 :cpu-model 'isa.x86::znver4 :cpu-mhz 5168 :memory :local)
(dx12-register-calibrated-pass-host :cal-dx12-uma
  :gpu-model 'isa.spirv::generic-gpu :cpu-model 'isa.x86::znver4 :cpu-mhz 5168 :memory :shared)

(let* ((h-d (core:passplan-host :cal-dx12-ad102))
       (h-u (core:passplan-host :cal-dx12-uma))
       (gd (cdr (assoc :graphics (getf h-d :engines))))
       (gu (cdr (assoc :graphics (getf h-u :engines)))))
  (assert (getf h-d :transfers))
  (assert (null (getf h-u :transfers)))
  (assert (> (getf gd :launch-cost) (getf gu :launch-cost)))
  ;; Independent graphics draw, async compute dispatch, and async copy writeback
  (let* ((ops (list
               (core:gfx->pass-op 'draw :id 1 :targets '(:rt-main)
                                  :items 400000 :bytes 65536 :label "gfx-draw")
               (core:gfx->pass-op 'dispatch :id 2 :src :sim-in :dst :sim-out
                                  :items 400000 :bytes 65536 :label "async-compute")
               (core:gfx->pass-op 'copy :id 3 :src :upload-src :dst :upload-dst
                                  :items 100000 :bytes 262144 :label "async-copy")))
         (plan-static (core:passplan-solve :dx12 ops :live-outs '(:rt-main :sim-out :upload-dst)))
         (v-static (core:passplan-verify ops plan-static))
         (plan-cal (core:passplan-solve :cal-dx12-ad102 ops :live-outs '(:rt-main :sim-out :upload-dst)))
         (v-cal (core:passplan-verify ops plan-cal)))
    (assert (eq (car v-static) :ok))
    (assert (eq (car v-cal) :ok))
    (let ((s1 (find 1 (getf plan-static :placement) :key (lambda (s) (getf s :id))))
          (s2 (find 2 (getf plan-static :placement) :key (lambda (s) (getf s :id))))
          (s3 (find 3 (getf plan-static :placement) :key (lambda (s) (getf s :id))))
          (ag-static (getf plan-static :async-groups))
          (ag-cal (getf plan-cal :async-groups)))
      (assert (eq (getf s1 :engine) :graphics))
      (assert (eq (getf s2 :engine) :compute))
      (assert (eq (getf s3 :engine) :copy))
      (assert (and ag-static (>= (length (first ag-static)) 2)))
      (assert (and ag-cal (>= (length (first ag-cal)) 2)))
      (format t "async-static: engines=~(~A/~A/~A~) groups=~D~%"
              (getf s1 :engine) (getf s2 :engine) (getf s3 :engine) (length ag-static))
      (format t "async-cal: groups=~D verified=ok~%" (length ag-cal)))))
