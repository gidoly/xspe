;;;; cost_passplan.lisp - calibrated DEFVKCOST pass-host & state-change-plan tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies:
;;;;   1. VK-DERIVE-PASS-HOST-PROPS feeds vkQueueSubmit (fixed + per-CB slope),
;;;;      pair barrier+barrier (merged vs unmerged delta), and reorder copies
;;;;      (batched copy savings) into calibrated pass hosts for ad102 and ga104,
;;;;      falling back cleanly on unmeasured generic-gpu.
;;;;   2. VK-ACTIVE-PASS-HOST selects calibrated host when *COST-GPU* has DEFVKCOST
;;;;      fits and falls back to static :VK when *COST-GPU* is generic-gpu or nil.
;;;;   3. VK-COST-HOOK-FROM-MODEL drives VK-STATE-CHANGE-PLAN with physically grounded,
;;;;      distinct weights for ad102/ga104 vs uncalibrated generic-gpu.

(in-package :isa.vk)

(setq *print-pretty* nil)

(flet ((eng (props name) (cdr (assoc name (getf props :engines))))
       (bar (props name) (cdr (assoc name (getf props :barriers)))))
  ;; 1. Derive calibrated pass-host props for ad102, ga104, and unmeasured generic-gpu
  (let* ((p-ad  (vk-derive-pass-host-props :gpu-model 'isa.spirv::ad102 :cpu-model 'isa.x86::znver4 :cpu-mhz 5168))
         (p-ga  (vk-derive-pass-host-props :gpu-model 'isa.spirv::ga104 :cpu-model 'isa.x86::znver4 :cpu-mhz 5168))
         (p-gen (vk-derive-pass-host-props :gpu-model 'isa.spirv::generic-gpu :cpu-model 'isa.x86::znver4 :cpu-mhz 5168))
         (sub-ad  (getf p-ad :submit-cost))
         (sub-ga  (getf p-ga :submit-cost))
         (sub-gen (getf p-gen :submit-cost))
         (cp-ad   (eng p-ad :copy))
         (cp-ga   (eng p-ga :copy))
         (cp-gen  (eng p-gen :copy)))
    ;; vkQueueSubmit fixed + per-CB slope are distinct and physically grounded
    (assert (> (getf sub-ad :fixed) (getf sub-ga :fixed)))
    (assert (> (getf sub-ad :per-cb) (getf sub-ga :per-cb)))
    (assert (= (getf sub-ad :fixed) (getf cp-ad :submit-fixed-cost)))
    (assert (= (getf sub-ad :per-cb) (getf cp-ad :submit-cb-cost)))
    (assert (/= (getf cp-ad :launch-cost) (getf cp-gen :launch-cost)))
    (assert (< (getf cp-ga :launch-cost) (getf cp-ad :launch-cost)))

    ;; pair barrier+barrier merged cost < sum of separate color + tex barriers
    (let ((ad-c (getf (bar p-ad :vk-barrier-color) :cost))
          (ad-t (getf (bar p-ad :vk-barrier-tex) :cost))
          (ad-m (getf (bar p-ad :vk-barrier-color-tex) :cost))
          (gen-m (getf (bar p-gen :vk-barrier-color-tex) :cost)))
      (assert (< ad-m (+ ad-c ad-t)))
      (assert (>= ad-m ad-c))
      (assert (/= ad-m gen-m)))

    ;; reorder copies batched copy saving drives :vk-barrier-transfer
    (let ((ad-xfer (getf (bar p-ad :vk-barrier-transfer) :cost))
          (ga-xfer (getf (bar p-ga :vk-barrier-transfer) :cost))
          (gen-xfer (getf (bar p-gen :vk-barrier-transfer) :cost)))
      (assert (= ad-xfer (getf cp-ad :copy-reorder-save-cost)))
      (assert (= ga-xfer (getf cp-ga :copy-reorder-save-cost)))
      (assert (/= ad-xfer gen-xfer))
      (assert (/= ad-xfer ga-xfer)))

    ;; Register calibrated hosts and verify passplan-solve + passplan-verify
    (dolist (pair '((:cal-cm1-ad102 . isa.spirv::ad102)
                    (:cal-cm1-ga104 . isa.spirv::ga104)
                    (:cal-cm1-generic . isa.spirv::generic-gpu)))
      (vk-register-calibrated-pass-host (car pair) :gpu-model (cdr pair)
                                        :cpu-model 'isa.x86::znver4 :cpu-mhz 5168)
      (let* ((ops (list (core:gfx->pass-op 'clear :id 1 :targets '(:rt))
                        (core:gfx->pass-op 'clear :id 2 :targets '(:rt))
                        (core:gfx->pass-op 'draw  :id 3 :targets '(:rt) :items 500000 :bytes 65536)
                        (core:gfx->pass-op 'flip  :id 4 :src :rt)))
             (plan (core:passplan-solve (car pair) ops))
             (v (core:passplan-verify ops plan)))
        (assert (eq (car v) :ok))))))

;; 2. VK-ACTIVE-PASS-HOST fallback vs calibrated registration
(let ((*cost-gpu* nil))
  (assert (eq (vk-active-pass-host :vk-cm1-active) :vk)))
(let ((*cost-gpu* 'isa.spirv::generic-gpu))
  (assert (eq (vk-active-pass-host :vk-cm1-active) :vk)))
(let ((*cost-gpu* 'isa.spirv::ad102))
  (let ((h (vk-active-pass-host :vk-cm1-active)))
    (assert (eq h :vk-cm1-active))
    ;; Barrier cover on calibrated host picks surgical color + depth barriers
    (let* ((mask (core::passplan-domains-mask '(:color :depth)))
           (cov (core:passplan-barrier-cover h mask)))
      (assert (member :vk-barrier-color (getf cov :primitives)))
      (assert (member :vk-barrier-depth (getf cov :primitives))))))

;; 3. VK-COST-HOOK-FROM-MODEL drives VK-STATE-CHANGE-PLAN with distinct calibrated weights
(let* ((dyn '("VK_DYNAMIC_STATE_DEPTH_TEST_ENABLE"))
       (fields '((depth test) (raster cull-mode)))
       (gen-hook (vk-cost-hook-from-model 'isa.spirv::generic-gpu))
       (ad-hook  (vk-cost-hook-from-model 'isa.spirv::ad102))
       (ga-hook  (vk-cost-hook-from-model 'isa.spirv::ga104)))
  (assert (null gen-hook))
  (assert (functionp ad-hook))
  (assert (functionp ga-hook))
  (let* ((plan-gen (let ((*vk-cost-hook* gen-hook))
                     (vk-state-change-plan fields :dynamic dyn)))
         (plan-ad  (let ((*vk-cost-hook* ad-hook))
                     (vk-state-change-plan fields :dynamic dyn)))
         (plan-ga  (let ((*vk-cost-hook* ga-hook))
                     (vk-state-change-plan fields :dynamic dyn)))
         (rst-gen  (let ((*vk-cost-hook* gen-hook))
                     (vk-state-change-plan '((attachment read)))))
         (rst-ad   (let ((*vk-cost-hook* ad-hook))
                     (vk-state-change-plan '((attachment read))))))
    (assert (eq (getf plan-gen :pipeline) :switch))
    (assert (eq (getf plan-ad  :pipeline) :switch))
    (assert (eq (getf plan-ga  :pipeline) :switch))
    (assert (eq (getf rst-gen  :pass) :restart))
    (assert (eq (getf rst-ad   :pass) :restart))
    ;; Calibrated ad102 pipeline/pass costs differ from static generic defaults
    (assert (/= (getf plan-ad :cost) (getf plan-gen :cost)))
    (assert (/= (getf rst-ad  :cost) (getf rst-gen  :cost)))
    (format t "cost-passplan: ok (ad102=~D ga104=~D generic=~D restart-ad102=~D restart-generic=~D)~%"
            (getf plan-ad :cost) (getf plan-ga :cost) (getf plan-gen :cost)
            (getf rst-ad :cost) (getf rst-gen :cost))))
