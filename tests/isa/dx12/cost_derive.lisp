;;;; cost_derive.lisp - Direct3D 12 pass-host, passplan policies, and model-derived cost hook.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies:
;;;;   1. :dx12 pass-host registration, PASSPLAN-DEFER-CLEAR-P :dx12, and
;;;;      PASSPLAN-BARRIER-BITS :dx12 surgical barrier masks.
;;;;   2. DX12-COST-HOOK-FROM-MODEL derives :pipeline/:bake and command prices from
;;;;      measured GPU command fits (ad102, navi22, raphael) normalized to dynamic state,
;;;;      fixing the 1000x underpricing of hardcoded :bake 100, while degrading cleanly
;;;;      to nil on unmeasured generic-gpu.
;;;;   3. DX12-REGISTER-CALIBRATED-PASS-HOST derives physical picosecond passplan hosts
;;;;      from DEFCOSTMODEL + command fits + live probes, and PASSPLAN-SOLVE + PASSPLAN-VERIFY
;;;;      pick CPU for tiny workloads and GPU for large workloads.

(in-package :isa.dx12)

(setq *print-pretty* nil)

;; 1. :dx12 pass-host registration and compile-time passplan policies
(let ((h (core:passplan-host :dx12)))
  (assert (eq (getf h :architecture) :imr))
  (assert (= (length (getf h :transfers)) 2))
  (assert (find :dx12-barrier-uav (getf h :barriers) :key (lambda (b) (getf b :name)))))

(let ((defer (core:passplan-defer-clear-p :dx12))
      (b-col (core:passplan-barrier-bits :dx12 '(:color)
               ((:dx12-barrier-color . 1) (:dx12-barrier-color-tex . 1) (:dx12-barrier-all . 7))))
      (b-dep (core:passplan-barrier-bits :dx12 '(:depth)
               ((:dx12-barrier-depth . 2) (:dx12-barrier-depth-tex . 2) (:dx12-barrier-all . 7))))
      (b-uav (core:passplan-barrier-bits :dx12 '(:shader)
               ((:dx12-barrier-uav . 4) (:dx12-barrier-all . 7))))
      (b-cd  (core:passplan-barrier-bits :dx12 '(:color :depth)
               ((:dx12-barrier-color . 1) (:dx12-barrier-depth . 2) (:dx12-barrier-all . 7)))))
  (assert (= defer 1))
  (assert (= b-col 1))
  (assert (= b-dep 2))
  (assert (= b-uav 4))
  (assert (= b-cd  3))
  (format t "passplan dx12: defer-clear=~D bits=color:~D/depth:~D/uav:~D/cd:~D~%"
          defer b-col b-dep b-uav b-cd))

;; 2. DX12-COST-HOOK-FROM-MODEL on generic-gpu vs measured ad102/navi22/raphael
(assert (null (dx12-cost-hook-from-model 'isa.spirv::generic-gpu)))
(let* ((gen-cached (let ((*dx12-cost-hook* (dx12-cost-hook-from-model 'isa.spirv::generic-gpu)))
                     (getf (dx12-state-change-plan '((raster cull-mode)) :pipeline-cached t) :cost)))
       (gen-bake   (let ((*dx12-cost-hook* (dx12-cost-hook-from-model 'isa.spirv::generic-gpu)))
                     (getf (dx12-state-change-plan '((raster cull-mode)) :pipeline-cached nil) :cost))))
  (assert (= gen-cached 4))
  (assert (= gen-bake 100))
  (format t "hook generic: cached=~D bake=~D~%" gen-cached gen-bake)
  (dolist (m '(isa.spirv::ad102 isa.spirv::navi22 isa.spirv::raphael))
    (let ((*dx12-cost-hook* (dx12-cost-hook-from-model m)))
      (assert (functionp *dx12-cost-hook*))
      (let ((vp   (dx12-cost "ID3D12GraphicsCommandList" "RSSetViewports"))
            (pipe (getf (dx12-state-change-plan '((raster cull-mode)) :pipeline-cached t) :cost))
            (bake (getf (dx12-state-change-plan '((raster cull-mode)) :pipeline-cached nil) :cost))
            (beg  (dx12-cost "ID3D12GraphicsCommandList4" "BeginRenderPass")))
        (assert (= vp 1))
        (assert (>= pipe 1))
        (assert (>= beg 1))
        (assert (> bake (* gen-bake 100)))
        (when (eq m 'isa.spirv::ad102)
          (assert (> bake (* gen-bake 1000))))
        (assert (< vp pipe))
        (assert (< pipe bake))
        (format t "hook ~(~A~): viewport=~D pipeline=~D begin-render=~D bake=~D~%"
                m vp pipe beg bake)))))

;; 3. Calibrated DX12 passplan hosts: discrete ad102/navi22 vs unified-memory raphael vs live probes & generic fallback
(dx12-register-calibrated-pass-host :dx12-cal-ad102
  :gpu-model 'isa.spirv::ad102 :cpu-model 'isa.x86::znver4 :cpu-mhz 5168 :memory :local)
(dx12-register-calibrated-pass-host :dx12-cal-navi22
  :gpu-model 'isa.spirv::navi22 :cpu-model 'isa.x86::znver4 :cpu-mhz 5168 :memory :local)
(dx12-register-calibrated-pass-host :dx12-cal-raphael
  :gpu-model 'isa.spirv::raphael :cpu-model 'isa.x86::znver4 :cpu-mhz 5168 :memory :shared)
(dx12-register-calibrated-pass-host :dx12-cal-generic
  :gpu-model 'isa.spirv::generic-gpu :cpu-model 'core::generic-cpu :memory :local)
(dx12-register-calibrated-pass-host :dx12-cal-probe
  :gpu-model 'isa.spirv::generic-gpu :cpu-model 'core::generic-cpu
  :cpu-probe '(:ok t :cycle-fs 200000 :op-fs 200000 :item-fs 2000000)
  :gpu-probe '(:ok t :uma nil :launch-fs 45000000000 :op-fs 150 :copy-mbps 24000))

(let* ((h-n22 (core:passplan-host :dx12-cal-navi22))
       (h-rap (core:passplan-host :dx12-cal-raphael))
       (g-n22 (cdr (assoc :graphics (getf h-n22 :engines))))
       (g-rap (cdr (assoc :graphics (getf h-rap :engines)))))
  (assert (getf h-n22 :transfers))
  (assert (null (getf h-rap :transfers)))
  (assert (eq (getf g-n22 :memory) :device))
  (assert (eq (getf g-rap :memory) :host))
  (assert (> (getf g-n22 :launch-cost) (getf g-rap :launch-cost)))
  (format t "pass-host navi22: launch-ps=~D xfer=~D | raphael: launch-ps=~D xfer=~D~%"
          (getf g-n22 :launch-cost) (length (getf h-n22 :transfers))
          (getf g-rap :launch-cost) (length (getf h-rap :transfers))))

(flet ((pick (host items bytes)
         (let* ((ops (list (core:gfx->pass-op 'draw :id 1 :targets '(:fb)
                                              :items items :bytes bytes :label "d")))
                (plan (core:passplan-solve host ops))
                (v (core:passplan-verify ops plan)))
           (assert (eq (car v) :ok))
           (getf (first (getf plan :placement)) :engine))))
  (let ((ad-tiny   (pick :dx12-cal-ad102   64     4096))
        (ad-big    (pick :dx12-cal-ad102   500000 65536))
        (n22-tiny  (pick :dx12-cal-navi22  64     4096))
        (n22-mid   (pick :dx12-cal-navi22  60000  65536))
        (n22-big   (pick :dx12-cal-navi22  500000 65536))
        (rap-tiny  (pick :dx12-cal-raphael 64     4096))
        (rap-mid   (pick :dx12-cal-raphael 60000  65536))
        (rap-big   (pick :dx12-cal-raphael 500000 65536))
        (gen-tiny  (pick :dx12-cal-generic 64     4096))
        (gen-big   (pick :dx12-cal-generic 500000 65536))
        (prb-tiny  (pick :dx12-cal-probe   64     4096))
        (prb-big   (pick :dx12-cal-probe   500000 65536)))
    (assert (eq ad-tiny  :cpu))
    (assert (eq ad-big   :graphics))
    (assert (eq n22-tiny :cpu))
    (assert (eq n22-mid  :cpu))
    (assert (eq n22-big  :graphics))
    (assert (eq rap-tiny :cpu))
    (assert (eq rap-mid  :graphics))
    (assert (eq rap-big  :graphics))
    (assert (eq gen-tiny :cpu))
    (assert (eq gen-big  :graphics))
    (assert (eq prb-tiny :cpu))
    (assert (eq prb-big  :graphics))
    (format t "picks ad102=~(~A/~A~) navi22=~(~A/~A/~A~) raphael=~(~A/~A/~A~) generic=~(~A/~A~) probe=~(~A/~A~)~%"
            ad-tiny ad-big n22-tiny n22-mid n22-big rap-tiny rap-mid rap-big gen-tiny gen-big prb-tiny prb-big)))
