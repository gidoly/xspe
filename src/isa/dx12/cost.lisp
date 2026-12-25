;;;; cost.lisp - Direct3D 12 state-change cost model and build-time plan selector.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Evaluates the cost of Direct3D 12 state transitions from the :cost and
;;;; :writes metadata attached by defdx12 and dx12-pipeline-writes. The host
;;;; cost hierarchy follows D3D12 hardware behavior:
;;;;   dynamic command-list state (:dynamic: viewports, scissors, topology, VBs, IBs, blend factor, stencil ref)
;;;;   < root / target / heap bindings (:bind)
;;;;   < monolithic PSO switch (:pipeline)
;;;;   < optional extended dynamic commands (:commands: List1/8/9)
;;;;   < render pass begin/end (:pass: List4)
;;;;   < data repack / rewrite (:data)
;;;;   < new PSO creation (:bake)
;;;;   < shader recompilation (:shader-key)

(in-package :isa.dx12)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *dx12-cost-classes*
    '((:dynamic    1)
      (:bind       2)
      (:pipeline   4)
      (:commands   8)
      (:draw       10)
      (:pass       20)
      (:data       50)
      (:bake       100)
      (:shader-key 200))
    "cost classes for Direct3D 12 state transitions, in ascending price order")

  (defvar *dx12-cost-hook* nil
    "nil, or a function (iface method class default-cost) -> cost")

  (defun dx12-cost-class (iface method)
    (let ((cmd (dx12-find-command iface method)))
      (or (getf (dx12c-sem cmd) :cost)
          (error "DX12 command ~A::~A has no :cost semantics" iface method))))

  (defun dx12-cost (iface method)
    (let* ((cls (dx12-cost-class iface method))
           (entry (assoc cls *dx12-cost-classes*)))
      (unless entry
        (error "unknown DX12 cost class ~S on ~A::~A (valid: ~{~S~^, ~})"
               cls iface method (mapcar #'car *dx12-cost-classes*)))
      (let ((base (second entry)))
        (if *dx12-cost-hook*
            (funcall *dx12-cost-hook* iface method cls base)
            base))))

  (defun dx12-class-price (cls &optional iface method)
    (let ((entry (assoc cls *dx12-cost-classes*)))
      (unless entry
        (error "unknown DX12 cost class ~S (valid: ~{~S~^, ~})"
               cls (mapcar #'car *dx12-cost-classes*)))
      (let ((base (second entry)))
        (if *dx12-cost-hook*
            (funcall *dx12-cost-hook* iface method cls base)
            base))))

  (defun dx12-measured-command-ns (model command &key group counts)
    "Measured CPU+GPU time in nanoseconds for host GPU COMMAND under MODEL (DEFVKCOST),
     or nil when MODEL has no positive measurement for it."
    (let* ((cpu (cost-command-price model command :group group :counts counts :metric :cpu))
           (gpu (cost-command-price model command :group group :counts counts :metric :gpu))
           (sum (+ (if (and (numberp cpu) (> cpu 0)) cpu 0.0d0)
                   (if (and (numberp gpu) (> gpu 0)) gpu 0.0d0))))
      (and (> sum 0.0d0) sum)))

  (defun dx12-cost-hook-from-model (&optional (model *cost-gpu*))
    "Build a *DX12-COST-HOOK* closure that prices D3D12 commands and :pipeline/:bake classes
     from MODEL's measured GPU command fits normalized to one dynamic-state command.
     Returns nil when MODEL has no measured command fits or no dynamic-state baseline;
     unmeasured commands fall back to *DX12-COST-CLASSES*'s DEFAULT."
    (let ((m (and model (find-cost-model model nil))))
      (when (and m (costm-commands m))
        (let ((dyn-ns (or (dx12-measured-command-ns m "vkCmdSetViewport")
                          (dx12-measured-command-ns m "vkCmdSetScissor")
                          (dx12-measured-command-ns m "vkCmdSetDepthTestEnable"))))
          (when (and dyn-ns (> dyn-ns 0.0d0))
            (lambda (iface method class default)
              (declare (ignore iface))
              (let ((ns (cond
                          ((or (eq class :bake)
                               (and method (or (string= method "CreateGraphicsPipelineState")
                                               (string= method "CreateComputePipelineState"))))
                           (or (dx12-measured-command-ns m "vkCreateGraphicsPipelines" :group "cold")
                               (dx12-measured-command-ns m "vkCreateGraphicsPipelines")
                               5000000.0d0))
                          ((or (eq class :pipeline)
                               (and method (string= method "SetPipelineState")))
                           (or (dx12-measured-command-ns m "vkCmdBindPipeline"
                                                         :group "graphics, switch shaders trivial<->medium, +draw(3, 1px) [trivial|medium]")
                               (dx12-measured-command-ns m "vkCmdBindPipeline")))
                          ((and method (string= method "RSSetViewports"))
                           (dx12-measured-command-ns m "vkCmdSetViewport"))
                          ((and method (string= method "RSSetScissorRects"))
                           (dx12-measured-command-ns m "vkCmdSetScissor"))
                          ((and method (string= method "OMSetBlendFactor"))
                           (dx12-measured-command-ns m "vkCmdSetBlendConstants"))
                          ((and method (or (string= method "OMSetStencilRef")
                                           (string= method "OMSetFrontAndBackStencilRef")))
                           (dx12-measured-command-ns m "vkCmdSetStencilReference"))
                          ((and method (string= method "RSSetDepthBias"))
                           (dx12-measured-command-ns m "vkCmdSetDepthBias"))
                          ((and method (string= method "IASetVertexBuffers"))
                           (dx12-measured-command-ns m "vkCmdBindVertexBuffers"))
                          ((and method (string= method "IASetIndexBuffer"))
                           (dx12-measured-command-ns m "vkCmdBindIndexBuffer"))
                          ((and method (or (string= method "SetGraphicsRootDescriptorTable")
                                           (string= method "SetComputeRootDescriptorTable")))
                           (dx12-measured-command-ns m "vkCmdBindDescriptorSets"))
                          ((and method (or (string= method "SetGraphicsRoot32BitConstants")
                                           (string= method "SetComputeRoot32BitConstants")))
                           (dx12-measured-command-ns m "vkCmdPushConstants"))
                          ((and method (or (string= method "BeginRenderPass")
                                           (string= method "EndRenderPass")))
                           (let ((pair (or (dx12-measured-command-ns m "vkCmdBeginRendering+End"
                                                                     :group "1 color rgba8 + depth d32 1024, load/store")
                                           (dx12-measured-command-ns m "vkCmdBeginRendering+End"))))
                             (and pair (/ pair 2.0d0))))
                          ((and method (string= method "DrawInstanced"))
                           (or (dx12-measured-command-ns m "vkCmdDraw"
                                                         :group "trivial, blend off, depth off"
                                                         :counts '(:vertices 3 :pixels 1))
                               (dx12-measured-command-ns m "vkCmdDraw")))
                          ((and method (string= method "DrawIndexedInstanced"))
                           (dx12-measured-command-ns m "vkCmdDrawIndexed"))
                          ((and method (string= method "Dispatch"))
                           (dx12-measured-command-ns m "vkCmdDispatch" :group "trivial" :counts '(:groups-of-64 1)))
                          ((and method (string= method "ClearRenderTargetView"))
                           (dx12-measured-command-ns m "vkCmdClearColorImage"))
                          ((and method (string= method "ClearDepthStencilView"))
                           (dx12-measured-command-ns m "vkCmdClearDepthStencilImage"))
                          ((and method (string= method "ResourceBarrier"))
                           (dx12-measured-command-ns m "vkCmdPipelineBarrier"))
                          ((and method (string= method "Barrier"))
                           (let ((ns (or (dx12-measured-command-ns m "vkCmdPipelineBarrier"
                                                                   :group "buffer 256B transfer->transfer, sync1")
                                         (dx12-measured-command-ns m "vkCmdPipelineBarrier"))))
                             (and ns (* ns 0.75d0))))
                          (t nil))))
                (if (and ns (> ns 0.0d0))
                    (max 1 (round (/ ns dyn-ns)))
                    default))))))))

  (defun dx12-field-writers (group field)
    "every (iface method) command whose :writes includes (GROUP FIELD)"
    (let ((gf (list group field))
          (out nil))
      (dolist (cmd (dx12-sem-cmds))
        (when (member gf (getf (dx12c-sem cmd) :writes) :test #'equal)
          (push (list (dx12c-iface cmd) (dx12c-name cmd)) out)))
      (nreverse out)))

  (defun dx12-pipeline-field-p (gf)
    (not (null (member gf *dx12-pipeline-writes* :test #'equal))))

  (defun dx12-cmd-id (spec)
    (format nil "~A::~A" (first spec) (second spec)))

  (defun dx12-cmd-class (spec)
    (dx12-cost-class (first spec) (second spec)))

  (defun dx12-cmd-cost (spec)
    (dx12-cost (first spec) (second spec)))

  (defun dx12-command-allowed-p (spec allowed)
    (let ((cls (dx12-cmd-class spec)))
      (cond
        ((member cls '(:dynamic :bind :pass :draw)) t)
        ((eq cls :commands)
         (or (member spec allowed :test #'equal)
             (member (dx12-cmd-id spec) allowed :test #'string-equal)
             (member (second spec) allowed :test #'string-equal)))
        (t nil))))

  (defun dx12-state-change-plan (fields &key (pipeline-cached t) commands)
    "costed transition plan (:cost n :steps s :commands c) for changing FIELDS"
    (let ((cost 0)
          (steps nil)
          (cmds nil)
          (pso-added nil))
      (dolist (gf fields)
        (let* ((writers (remove-if-not (lambda (w) (dx12-command-allowed-p w commands))
                                       (dx12-field-writers (first gf) (second gf))))
               (dynamic-writers (remove-if (lambda (w) (eq (dx12-cmd-class w) :pass)) writers)))
          (cond
            (dynamic-writers
             (let ((best (first dynamic-writers))
                   (best-cost (dx12-cmd-cost (first dynamic-writers))))
               (dolist (w (cdr dynamic-writers))
                 (let ((c (dx12-cmd-cost w)))
                   (when (< c best-cost)
                     (setq best w best-cost c))))
               (unless (member best cmds :test #'equal)
                 (push best cmds)
                 (incf cost best-cost)
                 (pushnew (dx12-cmd-class best) steps))))
            ((dx12-pipeline-field-p gf)
             (unless pso-added
               (setq pso-added t)
               (let ((step (if pipeline-cached :pipeline :bake)))
                 (incf cost (if pipeline-cached
                                (dx12-class-price :pipeline "ID3D12GraphicsCommandList" "SetPipelineState")
                                (dx12-class-price :bake "ID3D12Device" "CreateGraphicsPipelineState")))
                 (pushnew step steps))
               (pushnew '("ID3D12GraphicsCommandList" "SetPipelineState") cmds :test #'equal)))
            (writers
             (let ((best (first writers))
                   (best-cost (dx12-cmd-cost (first writers))))
               (unless (member best cmds :test #'equal)
                 (push best cmds)
                 (incf cost best-cost)
                 (pushnew (dx12-cmd-class best) steps))))
            ((eq (first gf) 'program)
             (incf cost (dx12-class-price :shader-key))
             (pushnew :shader-key steps))
            (t
             (incf cost (dx12-class-price :data))
             (pushnew :data steps)))))
      (list :cost cost :steps (nreverse steps) :commands (nreverse cmds))))

  ;; ---- core:gfx op planning ----

  (defun dx12-op-constant (form)
    (cond
      ((integerp form) form)
      ((and (consp form) (eq (car form) 'gfx-code))
       (eval form))
      (t :free)))

  (defun dx12-op-calls (op body)
    "collect argument lists for calls to OP's function inside BODY"
    (let ((fn (gop-fn op))
          (out nil))
      (labels ((walk (x)
                 (when (consp x)
                   (when (eq (car x) fn)
                     ;; Skip the leading gfx state argument.
                     (push (cddr x) out))
                   (mapc #'walk x))))
        (walk body))
      (nreverse out)))

  (defun dx12-find-gfx-op (name)
    (or (find name *gfx-ops* :key #'gop-name :test #'string-equal)
        (error "unknown core:gfx op ~S (known: ~{~S~^, ~})"
               name (mapcar #'gop-name *gfx-ops*))))

  (defun dx12-op-commands (name)
    "every (iface method fixed-plist) DX12 command that executes core:gfx op NAME"
    (let ((op (dx12-find-gfx-op name))
          (out nil))
      (dolist (cmd (dx12-sem-cmds))
        (let* ((sem (dx12c-sem cmd))
               (calls (dx12-op-calls op (getf sem :body))))
          (dolist (args calls)
            (let ((fixed (loop for p in (gop-params op)
                               for a in args
                               for v = (dx12-op-constant a)
                               unless (eq v :free)
                                 append (list (intern (symbol-name (first p)) :keyword) v))))
              (push (list (dx12c-iface cmd) (dx12c-name cmd) fixed) out)))))
      (nreverse out)))

  (defparameter *dx12-format-op-uses*
    '((texel . :texture)
      (vertex-element . :vertex)
      (write-back . :color))
    "core:gfx format op -> dx12-plan use")

  (defun dx12-format-op-plan (name format use)
    (declare (ignore name))
    (let* ((tf (texfmt-find format))
           (plan (and tf (dx12-plan tf use))))
      (if plan
          (list :cost (or (getf plan :cost) 1)
                :steps (list (list :format (getf plan :host) (getf plan :transform)))
                :commands nil
                :plan plan)
          (list :cost 1000 :steps (list (list :format nil :unsupported)) :commands nil :plan nil))))

  (defun dx12-plan-cost (iface method)
    (dx12-cost iface method))

  (defun dx12-fixed-match-p (fixed inputs values)
    "true when FIXED (from the gfx-op call) and optional INPUTS satisfy requested VALUES plist"
    (loop for (k v) on values by #'cddr
          always (let ((fv (getf fixed k :missing))
                       (iv (assoc k inputs :test #'string-equal)))
                   (cond
                     ((not (eq fv :missing)) (eql fv v))
                     (iv (member v (cdr iv) :test #'eql))
                     (t t)))))

  (defun dx12-op-plans (name &rest values)
    "ordered list of implementation plans for core:gfx op NAME with fixed VALUES"
    (let ((fmt-use (cdr (assoc name *dx12-format-op-uses* :test #'string-equal))))
      (if fmt-use
          (list (dx12-format-op-plan name (first values) fmt-use))
          (let ((plans nil))
            (dolist (entry (dx12-op-commands name))
              (destructuring-bind (iface method fixed) entry
                (let ((inputs (dx12-command-inputs iface method)))
                  (when (dx12-fixed-match-p fixed inputs values)
                    (push (list :cost (dx12-plan-cost iface method)
                                :steps (list (dx12-cost-class iface method))
                                :commands (list (list iface method))
                                :fixed fixed)
                          plans)))))
            (sort plans #'< :key (lambda (p) (getf p :cost)))))))

  (defun dx12-op-plan (name &rest values)
    (first (apply #'dx12-op-plans name values)))

  (defun dx12-key-hash (key)
    "FNV-1a 32-bit hash matching host_dx12_on in tools/ctil/resolute/dx12/dx12.c"
    (cost-key-hash (if (symbolp key) (string-downcase (symbol-name key)) key))))

(defmacro dx12-on (key)
  "1 when the D3D12 host enables KEY (a feature or command name), else 0"
  `(host-dx12-on ,(dx12-key-hash key)))

(defmacro dx12-op-case (op (&rest values) &body clauses)
  "pick the cheapest Direct3D 12 plan for core:gfx OP with VALUES fixed;
   clauses are ((\"IFACE\" \"METHOD\") form...) or (t form...)"
  (let* ((eval-values (loop for (k v) on values by #'cddr
                            append (list k (if (integerp v) v (eval v)))))
         (plans (apply #'dx12-op-plans op eval-values))
         (otherwise (cdr (assoc t clauses)))
         (named (remove t clauses :key #'car))
         (fallback (if otherwise `(progn ,@otherwise) nil)))
    (dolist (p (reverse plans) fallback)
      (let* ((cmds (getf p :commands))
             (matched (find-if (lambda (c) (member (car c) cmds :test #'equal)) named)))
        (when matched
          (let ((ext (remove-if-not (lambda (s) (eq (dx12-cmd-class s) :commands)) cmds)))
            (setq fallback
                  (if ext
                      `(if (and ,@(mapcar (lambda (s) `(/= (dx12-on ,(dx12-cmd-id s)) 0)) ext))
                           (progn ,@(cdr matched))
                           ,fallback)
                      `(progn ,@(cdr matched))))))))))

;;; ---- heterogeneous pass-planner host models (src/core/passplan.lisp) -----------------------------
;;;
;;; Direct3D 12 host cost models for the generalized pass planner (core:passplan-solve):
;;;   - :dx12 discrete PCIe GPU (:memory :device) paired with host :cpu (:memory :host), with
;;;           explicit host<->device upload/readback transfer latency + per-KiB PCIe bandwidth cost.

(define-pass-host :dx12
  :architecture :imr
  :engines ((:cpu      :memory :host :pass-capable nil
                       :ops (:draw :clear :clear-masked :dispatch :copy :fill :resolve :write-back :flip :shade-vp :shade-fp)
                       :base-cost 20 :launch-cost 0 :per-item-cost 24
                       :op-item-cost ((:clear . 1) (:copy . 1) (:fill . 1) (:write-back . 1) (:shade-vp . 24) (:shade-fp . 24))
                       :switch-cost 0 :async-with (:graphics :compute :copy))
            (:graphics :memory :device :pass-capable t
                       :ops (:draw :draw-indirect :clear :clear-masked :copy :fill :resolve :write-back :flip :shade-vp :shade-fp)
                       :base-cost 4 :op-cost ((:copy . 8) (:fill . 6))
                       :launch-cost 60000 :per-item-cost 1 :op-item-cost ((:clear . 0) (:fill . 0) (:shade-vp . 1) (:shade-fp . 1))
                       :switch-cost 15 :async-with (:cpu :compute :copy))
            (:compute  :memory :device :pass-capable nil
                       :ops (:dispatch :dispatch-indirect :copy :fill :resolve :write-back :shade-vp :shade-fp)
                       :base-cost 4 :op-cost ((:copy . 6) (:fill . 5))
                       :launch-cost 55000 :per-item-cost 1 :op-item-cost ((:copy . 0) (:fill . 0) (:shade-vp . 1) (:shade-fp . 1))
                       :switch-cost 15 :async-with (:cpu :graphics :copy))
            (:copy     :memory :device :pass-capable nil
                       :ops (:copy :fill :write-back)
                       :base-cost 3 :launch-cost 35000 :per-item-cost 0
                       :switch-cost 10 :async-with (:cpu :graphics :compute)))
  :transfers ((:host   :device :launch 25000 :per-kib 80  :domains (:copy :host))
              (:device :host   :launch 45000 :per-kib 90  :domains (:copy :host)))
  :pass-cost (:begin 30 :end 30 :load-ram 40 :store-ram 40 :load-clear 6
              :load-discard 0 :store-discard 0
              :tile-read nil :pixel-interlock 12)
  :barriers ((:dx12-barrier-color     :cost 16  :domains (:color))
             (:dx12-barrier-depth     :cost 16  :domains (:depth))
             (:dx12-barrier-tex       :cost 14  :domains (:texture))
             (:dx12-barrier-uav       :cost 18  :domains (:shader))
             (:dx12-barrier-vertex    :cost 12  :domains (:vertex))
             (:dx12-barrier-transfer  :cost 14  :domains (:copy))
             (:dx12-barrier-host      :cost 28  :domains (:host))
             (:dx12-fence-sync        :cost 28  :domains (:host))
             (:dx12-barrier-color-tex :cost 24  :domains (:color :texture))
             (:dx12-barrier-depth-tex :cost 24  :domains (:depth :texture))
             (:dx12-barrier-all       :cost 120 :domains (:all))))

;;; ---- calibrated Direct3D 12 pass-host derivation (DEFCOSTMODEL + command fits + live probes) -----

(defun dx12-pass-cpu-mhz (cpu-model cpu-mhz cpu-probe)
  (cond
    ((and cpu-probe (getf cpu-probe :ok)
          (integerp (getf cpu-probe :cycle-fs)) (> (getf cpu-probe :cycle-fs) 0))
     (max 1 (round 1000000000 (getf cpu-probe :cycle-fs))))
    ((and (integerp cpu-mhz) (> cpu-mhz 0)) cpu-mhz)
    ((and (boundp 'core::*cpu-clusters*) (symbol-value 'core::*cpu-clusters*))
     (let ((best 0))
       (dolist (c (symbol-value 'core::*cpu-clusters*) (if (> best 0) best 4000))
         (let ((mhz (getf (cdr c) :clock-mhz)))
           (when (and (integerp mhz) (> mhz best)) (setq best mhz))))))
    (t
     (let* ((m (and cpu-model (find-cost-model cpu-model nil)))
            (mhz (and m (getf (costm-props m) :clock-mhz))))
       (if (and (integerp mhz) (> mhz 0)) mhz 4000)))))

(defun dx12-bar-upload-cap-bytes (&optional (model *cost-gpu*))
  "Declarative BAR1 host-visible VRAM upload ring cap in bytes for MODEL, or nil when uncapped."
  (gfx-bar-upload-cap-bytes model))

(defun dx12-upload-ring-cap-bytes (&optional (model *cost-gpu*) (default (* 256 1024 1024)))
  "Derived Direct3D 12 BAR upload ring cap in bytes for MODEL, defaulting to DEFAULT when uncapped."
  (gfx-upload-ring-cap-bytes model default))

(defun dx12-derive-pass-host-props (&key (gpu-model *cost-gpu*) (cpu-model *cost-cpu*)
                                         cpu-mhz memory architecture link-mbps
                                         cpu-probe gpu-probe
                                         (render-passes-tier nil render-passes-tier-p)
                                         (render-passes nil render-passes-p))
  "Derive a DEFINE-PASS-HOST property list in picoseconds for D3D12 from GPU-MODEL
   (DEFCOSTMODEL + command fits), CPU-MODEL, and optional live CPU-PROBE / GPU-PROBE
   measurements, with clean generic fallback when no measured command fits exist."
  (let* ((gm (and gpu-model (find-cost-model gpu-model nil)))
         (gprops (and gm (costm-props gm)))
         (cm (and cpu-model (find-cost-model cpu-model nil)))
         (gp-ok (and gpu-probe (getf gpu-probe :ok)))
         (cp-ok (and cpu-probe (getf cpu-probe :ok)))
         (shared-p (or (eq memory :shared)
                       (and gp-ok (getf gpu-probe :uma))))
         (gpu-upload-heap-p (and gp-ok (getf gpu-probe :gpu-upload-heap)))
         (unrestricted-copy-pitch-p (and gp-ok (getf gpu-probe :unrestricted-copy-pitch)))
         (enhanced-barriers-p (and gp-ok (getf gpu-probe :enhanced-barriers)))
         (rp-tier (cond
                    ((and render-passes-tier-p (integerp render-passes-tier))
                     (max 0 render-passes-tier))
                    ((and gp-ok (integerp (getf gpu-probe :render-passes-tier)))
                     (max 0 (getf gpu-probe :render-passes-tier)))
                    ((and gp-ok (getf gpu-probe :render-passes-tier2)) 2)
                    ((and gp-ok (getf gpu-probe :render-passes-tier1)) 1)
                    (t 0)))
         (rp-disabled-p (or (and render-passes-p (null render-passes))
                            (and (not render-passes-p) gp-ok
                                 (member :render-passes gpu-probe)
                                 (null (getf gpu-probe :render-passes)))))
         (rp-hw-p (and (not rp-disabled-p)
                       (or (>= rp-tier 1)
                           (and render-passes-p render-passes
                                (not (and render-passes-tier-p (eql rp-tier 0)))))))
         (bar-cap (gfx-bar-upload-cap-bytes gm shared-p))
         (arch (or architecture (getf gprops :architecture) :imr))
         (gpu-mem (if shared-p :host :device))
         ;; CPU physical timing (ps)
         (mhz (dx12-pass-cpu-mhz cpu-model cpu-mhz cpu-probe))
         (cyc-ps (/ 1000000.0d0 mhz))
         (cpu-fadd-u (or (and cm (cost-kind-units cm :fadd)) 0.25d0))
         (cpu-alu-u (or (and cm (cost-kind-units cm :alu)) 0.375d0))
         (cpu-item-ps (cond
                        ((and cp-ok (integerp (getf cpu-probe :item-fs)) (> (getf cpu-probe :item-fs) 0))
                         (max 1 (round (getf cpu-probe :item-fs) 1000)))
                        (t (max 1 (round (* 64.0d0 cpu-fadd-u cyc-ps))))))
         (cpu-vp-ps (max 1 (round (* 48.0d0 cpu-fadd-u cyc-ps))))
         (cpu-fp-ps (max 1 (round (* 80.0d0 cpu-fadd-u cyc-ps))))
         (cpu-mem-ps (max 1 (round (* 4.0d0 cpu-alu-u cyc-ps))))
         (cpu-base-ps (max 1 (round (* 20.0d0 cyc-ps))))
         ;; GPU launch & throughput timing (ps)
         (rt-ns (or (and gp-ok (integerp (getf gpu-probe :launch-fs)) (> (getf gpu-probe :launch-fs) 0)
                         (/ (getf gpu-probe :launch-fs) 1000000.0d0))
                    (and gm (costm-commands gm)
                         (cost-command-price gm "vkWaitForFences"
                                             :group "submit+wait round trip" :metric :cpu))
                    (if shared-p 20000.0d0 60000.0d0)))
         (launch-ps (max 1 (round (* rt-ns 1000.0d0))))
         (copy-launch-ps (max 1 (round (* rt-ns 600.0d0))))
         (gpu-op-fs (or (and gp-ok (integerp (getf gpu-probe :op-fs)) (> (getf gpu-probe :op-fs) 0)
                             (getf gpu-probe :op-fs))
                        (and gprops (integerp (getf gprops :fadd-fs)) (> (getf gprops :fadd-fs) 0)
                             (getf gprops :fadd-fs))))
         (disp-heavy-ns (and gm (costm-commands gm)
                             (let ((d0 (cost-command-price gm "vkCmdDispatch" :group "heavy"
                                                           :counts '(:groups-of-64 0) :metric :gpu))
                                   (d1 (cost-command-price gm "vkCmdDispatch" :group "heavy"
                                                           :counts '(:groups-of-64 1) :metric :gpu)))
                               (and (numberp d0) (numberp d1) (> d1 d0) (- d1 d0)))))
         (gpu-item-ps (cond
                        (gpu-op-fs (max 1 (round (* 64 gpu-op-fs) 1000)))
                        (disp-heavy-ns (max 1 (round (* disp-heavy-ns 1000.0d0) 64)))
                        (t (if shared-p 200 16))))
         ;; Recording / command overhead (ps)
         (draw-base-ps (let ((ns (and gm (costm-commands gm)
                                      (dx12-measured-command-ns gm "vkCmdDraw"
                                                                :group "trivial, blend off, depth off"
                                                                :counts '(:vertices 3 :pixels 1)))))
                         (max 1 (round (* (or ns 50.0d0) 1000.0d0)))))
         (disp-base-ps (let ((ns (and gm (costm-commands gm)
                                      (dx12-measured-command-ns gm "vkCmdDispatch"
                                                                :group "trivial"
                                                                :counts '(:groups-of-64 1)))))
                         (max 1 (round (* (or ns 50.0d0) 1000.0d0)))))
         (copy-base-ps (let* ((ns (and gm (costm-commands gm)
                                       (dx12-measured-command-ns gm "vkCmdCopyBuffer"
                                                                 :group "src device-local"
                                                                 :counts '(:bytes 0))))
                              (base (max 1 (round (* (or ns 100.0d0) 1000.0d0)))))
                         (if unrestricted-copy-pitch-p
                             (max 1 (round (* base 3) 4))
                             base)))
         (switch-ps (let ((ns (and gm (costm-commands gm)
                                   (or (dx12-measured-command-ns gm "vkCmdBindPipeline"
                                                                 :group "graphics, switch shaders trivial<->medium, +draw(3, 1px) [trivial|medium]")
                                       (dx12-measured-command-ns gm "vkCmdBindPipeline")))))
                      (max 1 (round (* (or ns 1500.0d0) 1000.0d0)))))
         ;; Cross-queue ID3D12CommandQueue::Signal + Wait fence-sync cost (ps)
         (fence-ns (or (and gm (costm-commands gm)
                            (dx12-measured-command-ns gm "vkSignalSemaphore" :group "host signal"))
                       2200.0d0))
         (fence-sync-ps (max 1 (round (* fence-ns 1000.0d0))))
         (queue-switch-ps (max switch-ps fence-sync-ps))
         ;; Host <-> Device transfer cost (ps/KiB), omitted for unified memory
         (copy-mbps (or (and gp-ok (integerp (getf gpu-probe :copy-mbps)) (> (getf gpu-probe :copy-mbps) 0)
                             (getf gpu-probe :copy-mbps))
                        (and (integerp link-mbps) (> link-mbps 0) link-mbps)
                        (and gm (costm-commands gm)
                             (let ((t0 (cost-command-price gm "vkCmdCopyBuffer" :group "src host-visible"
                                                           :counts '(:bytes 0) :metric :gpu))
                                   (t1 (cost-command-price gm "vkCmdCopyBuffer" :group "src host-visible"
                                                           :counts '(:bytes 1048576) :metric :gpu)))
                               (and (numberp t0) (numberp t1) (> t1 t0)
                                    (max 1 (round (/ (* 1048576.0d0 1000.0d0) (- t1 t0)))))))))
         (per-kib-ps (if (and copy-mbps (> copy-mbps 0))
                         (max 1 (round (/ (* 1024.0d0 1000000.0d0) copy-mbps)))
                         64000))
         (transfers (unless shared-p
                      (list (list :host :device
                                  :launch (max 1 (round launch-ps (if gpu-upload-heap-p 4 2)))
                                  :per-kib per-kib-ps :domains '(:copy :host))
                            (list :device :host :launch launch-ps
                                  :per-kib per-kib-ps :domains '(:copy :host)))))
         ;; Render pass & barrier costs (ps)
         (rp-load-ns (and gm (costm-commands gm)
                          (or (dx12-measured-command-ns gm "vkCmdBeginRendering+End"
                                                        :group "1 color rgba8 + depth d32 1024, load/store")
                              (dx12-measured-command-ns gm "vkCmdBeginRendering+End"))))
         (rp-clear-ns (and gm (costm-commands gm)
                           (dx12-measured-command-ns gm "vkCmdBeginRendering+End"
                                                     :group "1 color rgba8 + depth d32 1024, clear/store")))
         (rp-half-ps (max 1 (round (* (or rp-load-ns 1000.0d0) 500.0d0))))
         (rp-ram-ps (* rp-half-ps 2))
         (rp-clear-base-ps (if (and rp-clear-ns rp-load-ns (> rp-clear-ns rp-load-ns))
                               (max 1 (round (* (- rp-clear-ns rp-load-ns) 1000.0d0)))
                               (max 1 (round rp-half-ps 4))))
         (rp-clear-ps (cond
                        ((and rp-hw-p (>= rp-tier 2))
                         (max 1 (round rp-clear-base-ps 4)))
                        (rp-hw-p
                         (max 1 (round rp-clear-base-ps 2)))
                        (t rp-clear-base-ps)))
         (rp-load-discard-ps (if rp-hw-p 0 rp-ram-ps))
         (rp-store-discard-ps (if rp-hw-p 0 rp-ram-ps))
         (bar-xfer-ns (and gm (costm-commands gm)
                           (or (dx12-measured-command-ns gm "vkCmdPipelineBarrier"
                                                         :group "buffer 256B transfer->transfer, sync1")
                               (dx12-measured-command-ns gm "vkCmdPipelineBarrier"))))
         (bar-comp-ns (and gm (costm-commands gm)
                           (dx12-measured-command-ns gm "vkCmdPipelineBarrier"
                                                     :group "buffer 64MiB transfer->compute, sync1")))
         (bar-all-ns (and gm (costm-commands gm)
                          (dx12-measured-command-ns gm "vkCmdPipelineBarrier"
                                                    :group "execution only all->all, sync1")))
         (bar-xfer-base (max 1 (round (* (or bar-xfer-ns 1500.0d0) 1000.0d0))))
         (bar-comp-base (max bar-xfer-base (round (* (or bar-comp-ns (or bar-xfer-ns 2000.0d0)) 1000.0d0))))
         (bar-xfer-ps (if enhanced-barriers-p
                          (max 1 (round (* bar-xfer-base 3) 4))
                          bar-xfer-base))
         (bar-comp-ps (if enhanced-barriers-p
                          (max bar-xfer-ps (round (* bar-comp-base 3) 4))
                          bar-comp-base))
         (bar-all-ps (max (* bar-comp-base 2) (round (* (or bar-all-ns (* (or bar-xfer-ns 2000.0d0) 4.0d0)) 1000.0d0)))))
    (list :architecture arch
          :bar-upload-cap-bytes bar-cap
          :engines (list
                    (list :cpu :memory :host :pass-capable nil
                          :ops '(:draw :clear :clear-masked :dispatch :copy :fill :resolve :write-back :flip :shade-vp :shade-fp)
                          :base-cost cpu-base-ps :launch-cost 0 :per-item-cost cpu-item-ps
                          :op-item-cost (list (cons :clear cpu-mem-ps) (cons :copy cpu-mem-ps)
                                              (cons :fill cpu-mem-ps) (cons :write-back cpu-mem-ps)
                                              (cons :shade-vp cpu-vp-ps) (cons :shade-fp cpu-fp-ps))
                          :switch-cost 0 :async-with '(:graphics :compute :copy))
                    (list :graphics :memory gpu-mem :pass-capable t
                          :ops '(:draw :draw-indirect :clear :clear-masked :copy :fill :resolve :write-back :flip :shade-vp :shade-fp)
                          :base-cost draw-base-ps :op-cost (list (cons :copy copy-base-ps) (cons :fill copy-base-ps))
                          :launch-cost launch-ps :per-item-cost gpu-item-ps
                          :op-item-cost (list (cons :clear 0) (cons :fill 0)
                                              (cons :shade-vp gpu-item-ps) (cons :shade-fp gpu-item-ps))
                          :switch-cost queue-switch-ps :async-with '(:cpu :compute :copy))
                    (list :compute :memory gpu-mem :pass-capable nil
                          :ops '(:dispatch :dispatch-indirect :copy :fill :resolve :write-back :shade-vp :shade-fp)
                          :base-cost disp-base-ps :op-cost (list (cons :copy copy-base-ps) (cons :fill copy-base-ps))
                          :launch-cost launch-ps :per-item-cost gpu-item-ps
                          :op-item-cost (list (cons :copy 0) (cons :fill 0)
                                              (cons :shade-vp gpu-item-ps) (cons :shade-fp gpu-item-ps))
                          :switch-cost queue-switch-ps :async-with '(:cpu :graphics :copy))
                    (list :copy :memory gpu-mem :pass-capable nil
                          :local-capacity bar-cap
                          :ops '(:copy :fill :write-back)
                          :base-cost copy-base-ps :launch-cost copy-launch-ps :per-item-cost 0
                          :switch-cost (max 1 (round queue-switch-ps 2)) :async-with '(:cpu :graphics :compute)))
          :transfers transfers
          :pass-cost (list :begin rp-half-ps :end rp-half-ps
                           :load-ram rp-ram-ps :store-ram rp-ram-ps
                           :load-clear rp-clear-ps
                           :load-discard rp-load-discard-ps
                           :store-discard rp-store-discard-ps
                           :tile-read (if (eq arch :tbdr) (max 1 (round rp-half-ps 4)) nil)
                           :pixel-interlock (if (eq arch :tbdr) nil (max 1 (round rp-half-ps 2))))
          :barriers (list (list :dx12-barrier-color     :cost bar-comp-ps :domains '(:color))
                          (list :dx12-barrier-depth     :cost bar-comp-ps :domains '(:depth))
                          (list :dx12-barrier-tex       :cost bar-xfer-ps :domains '(:texture))
                          (list :dx12-barrier-uav       :cost bar-comp-ps :domains '(:shader))
                          (list :dx12-barrier-vertex    :cost bar-xfer-ps :domains '(:vertex))
                          (list :dx12-barrier-transfer  :cost bar-xfer-ps :domains '(:copy))
                          (list :dx12-barrier-host      :cost (* bar-comp-ps 2) :domains '(:host))
                          (list :dx12-fence-sync        :cost fence-sync-ps :domains '(:host))
                          (list :dx12-barrier-color-tex :cost (+ bar-comp-ps (round bar-xfer-ps 2)) :domains '(:color :texture))
                          (list :dx12-barrier-depth-tex :cost (+ bar-comp-ps (round bar-xfer-ps 2)) :domains '(:depth :texture))
                          (list :dx12-barrier-all       :cost bar-all-ps :domains '(:all))))))

(defun dx12-register-calibrated-pass-host (host-name &rest args)
  "Derive and register calibrated Direct3D 12 pass-planner host HOST-NAME in
   core:*passplan-hosts* from GPU/CPU cost models and/or live silicon probes
   (see DX12-DERIVE-PASS-HOST-PROPS)."
  (core::register-pass-host host-name (apply #'dx12-derive-pass-host-props args))
  host-name)

;;; ---- D3D12 root-signature binding cost model (64-DWORD budget) -------------------------------------
;;;
;;; Weighs SetGraphicsRoot32BitConstants (ceil(bytes/4) DWORDs) vs
;;; SetGraphicsRootConstantBufferView (2 DWORDs, 0 descriptor heap writes) vs
;;; SetGraphicsRootDescriptorTable (1 DWORD shared) + CreateConstantBufferView
;;; within D3D12's 64-DWORD root signature budget, priced from *COST-GPU* with
;;; clean generic fallbacks when unmeasured.

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *dx12-root-signature-max-dwords* 64
    "Direct3D 12 root signature hard limit in 32-bit DWORDs")

  (defun dx12-binding-plan (banks &key (model *cost-gpu*) (budget *dx12-root-signature-max-dwords*)
                                       (reserved-dwords 0) (allow-root-constants t)
                                       (max-root-constant-bytes 16))
    "Allocate D3D12 root-signature slots for BANKS within BUDGET (default 64 DWORDs).
     Each bank is a plist (:id N :bytes B :churn C [:kind :cbv|:srv|:uav|:sampler]).
     Promotes highest-savings-per-DWORD CB banks to root 32-bit constants (ceil(B/4)
     DWORDs) or root CBVs (2 DWORDs), spilling remaining banks into a 1-DWORD CBV
     descriptor table priced with CreateConstantBufferView + SetGraphicsRootDescriptorTable."
    (let* ((m (and model (find-cost-model model nil)))
           (has-fits (and m (not (null (costm-commands m)))))
           (avail-budget (max 0 (- budget reserved-dwords)))
           (root-cbv-ns (and has-fits
                             (or (dx12-measured-command-ns m "vkCmdBindDescriptorBuffersEXT+Offsets"
                                                           :group "bind buffers + set offsets [trivial]")
                                 (dx12-measured-command-ns m "vkCmdPushDescriptorSetKHR"
                                                           :group "1 UBO, alternate offsets [trivial]"))))
           (table-set-ns (and has-fits
                              (dx12-measured-command-ns m "vkCmdBindDescriptorSets"
                                                        :group "alone" :counts '(:sets 1))))
           (root-cbv-ps (if root-cbv-ns (max 1 (round (* root-cbv-ns 1000.0d0))) 15000))
           (table-set-ps (if table-set-ns (max 1 (round (* table-set-ns 1000.0d0))) 24000))
           (cbv-create-ps (max 1 (round (* table-set-ps 3) 4)))
           (per-table-bank-ps (+ cbv-create-ps table-set-ps)))
      (flet ((root-const-ps (bytes)
               (let ((ns (and has-fits
                              (dx12-measured-command-ns m "vkCmdPushConstants"
                                                        :group "alone" :counts (list :bytes bytes)))))
                 (if ns
                     (max 1 (round (* ns 1000.0d0)))
                     (+ 12000 (* (max 0 bytes) 60))))))
        (let ((candidates nil)
              (table-only nil)
              (idx 0))
          (dolist (b banks)
            (let* ((id (or (getf b :id) idx))
                   (bytes (or (getf b :bytes) 256))
                   (churn (max 1 (or (getf b :churn) 1)))
                   (kind (or (getf b :kind) :cbv))
                   (tbl-cost (* churn per-table-bank-ps)))
              (incf idx)
              (if (eq kind :cbv)
                  (let* ((rc-dwords (max 1 (ceiling bytes 4)))
                         (rc-ok (and allow-root-constants
                                     (> bytes 0)
                                     (<= bytes max-root-constant-bytes)))
                         (rc-cost (and rc-ok (* churn (root-const-ps bytes))))
                         (cbv-cost (* churn root-cbv-ps))
                         (use-rc (and rc-ok (< rc-cost cbv-cost) (< rc-cost tbl-cost)))
                         (tier (if use-rc :root-constants :root-cbv))
                         (dwords (if use-rc rc-dwords 2))
                         (cmd (if use-rc
                                  "ID3D12GraphicsCommandList::SetGraphicsRoot32BitConstants"
                                  "ID3D12GraphicsCommandList::SetGraphicsRootConstantBufferView"))
                         (cost (if use-rc rc-cost cbv-cost))
                         (savings (max 0 (- tbl-cost cost))))
                    (push (list :id id :bytes bytes :churn churn :kind kind
                                :tier tier :dwords dwords :command cmd
                                :cost-ps cost :table-cost-ps tbl-cost
                                :savings savings :ratio (/ (float savings 1.0d0) dwords))
                          candidates))
                  (push (list :id id :bytes bytes :churn churn :kind kind
                              :tier :cbv-table :dwords 0
                              :command "ID3D12GraphicsCommandList::SetGraphicsRootDescriptorTable"
                              :cost-ps tbl-cost :table-cost-ps tbl-cost)
                        table-only))))
          (setq candidates
                (stable-sort (nreverse candidates)
                             (lambda (a b)
                               (let ((ra (getf a :ratio)) (rb (getf b :ratio)))
                                 (cond ((> ra rb) t)
                                       ((< ra rb) nil)
                                       ((> (getf a :churn) (getf b :churn)) t)
                                       ((< (getf a :churn) (getf b :churn)) nil)
                                       (t (< (getf a :id) (getf b :id))))))))
          (let* ((all-root-dwords (reduce #'+ candidates :key (lambda (c) (getf c :dwords)) :initial-value 0))
                 (needs-table (or (not (null table-only)) (> all-root-dwords avail-budget)))
                 (root-budget (if needs-table (max 0 (- avail-budget 1)) avail-budget))
                 (used-root 0)
                 (promoted nil)
                 (spilled (nreverse table-only))
                 (root-cbv-count 0)
                 (root-const-count 0))
            (dolist (c candidates)
              (let ((dw (getf c :dwords)))
                (if (and (> (getf c :savings) 0) (<= (+ used-root dw) root-budget))
                    (progn
                      (incf used-root dw)
                      (if (eq (getf c :tier) :root-constants)
                          (incf root-const-count)
                          (incf root-cbv-count))
                      (push (list :id (getf c :id) :bytes (getf c :bytes)
                                  :churn (getf c :churn) :kind (getf c :kind)
                                  :tier (getf c :tier) :dwords dw
                                  :cost-ps (getf c :cost-ps)
                                  :command (getf c :command))
                            promoted))
                    (push (list :id (getf c :id) :bytes (getf c :bytes)
                                :churn (getf c :churn) :kind (getf c :kind)
                                :tier :cbv-table :dwords 0
                                :cost-ps (getf c :table-cost-ps)
                                :command "ID3D12GraphicsCommandList::SetGraphicsRootDescriptorTable")
                          spilled))))
            (let* ((promoted-list (nreverse promoted))
                   (spilled-list (nreverse spilled))
                   (table-used (if spilled-list 1 0))
                   (used-total (+ reserved-dwords used-root table-used))
                   (assignments (append promoted-list spilled-list))
                   (total-cost (reduce #'+ assignments :key (lambda (a) (getf a :cost-ps)) :initial-value 0))
                   (all-table-cost (reduce #'+ banks
                                           :key (lambda (b) (* (max 1 (or (getf b :churn) 1)) per-table-bank-ps))
                                           :initial-value 0)))
              (list :budget budget
                    :used-dwords used-total
                    :remaining-dwords (max 0 (- budget used-total))
                    :total-cost-ps total-cost
                    :table-cost-ps all-table-cost
                    :root-cbv-count root-cbv-count
                    :root-const-count root-const-count
                    :table-count (length spilled-list)
                    :model (and m (costm-name m))
                    :assignments assignments))))))))
