;;;; cost_descriptor.lisp - verify vk-descriptor-plan and GPL/Shader-Objects state-change pricing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.vk)

(setq *print-pretty* nil)

;; 1. vk-descriptor-plan on measured ad102 (DEFVKCOST fits, zero hardcoded vendor checks)
(let* ((*vk-limits-source* :spec)
       (*driver-bans* nil)
       (p-cb (vk-descriptor-plan :model 'isa.spirv::ad102 :bytes 64 :descriptors 1 :dynamic-ubos 1 :sets 1))
       (p-tex (vk-descriptor-plan :model 'isa.spirv::ad102 :bytes 64 :descriptors 4 :dynamic-ubos 1 :sets 1 :images 2))
       (p-gen (vk-descriptor-plan :model 'isa.spirv::generic-gpu :bytes 64 :descriptors 1 :dynamic-ubos 1 :sets 1)))
  (assert (getf p-cb :measured))
  (assert (= (length (getf p-cb :tiers)) 5))
  (assert (null (getf p-cb :rejected)))
  ;; Ranked strictly non-decreasing by cost-ps
  (let ((costs (mapcar (lambda (e) (getf e :cost-ps)) (getf p-cb :tiers))))
    (assert (equal costs (sort (copy-list costs) #'<))))
  ;; Push constants cannot bind images; rejected with :limit-exceeded
  (assert (find :push-constants (getf p-tex :rejected) :key (lambda (e) (getf e :tier))))
  (assert (eq :limit-exceeded
              (getf (find :push-constants (getf p-tex :rejected) :key (lambda (e) (getf e :tier))) :reason)))
  ;; Generic fallback works cleanly when unmeasured
  (assert (not (getf p-gen :measured)))
  (assert (= (length (getf p-gen :tiers)) 5))
  (format t "ad102-cb: best=~(~A~) cost-ps=~D order=~{~(~A~)~^,~}~%"
          (getf p-cb :best) (getf p-cb :cost-ps)
          (mapcar (lambda (e) (getf e :tier)) (getf p-cb :tiers)))
  (format t "generic-cb: best=~(~A~) cost-ps=~D~%"
          (getf p-gen :best) (getf p-gen :cost-ps)))

;; 2. Respects driver-banned and vk-limit (maxDescriptorSetUniformBuffersDynamic, maxPushConstantsSize, maxPushDescriptors)
(let ((*vk-limits-source* :spec)
      (*driver-bans* '((1 :off :extension "VK_EXT_descriptor_buffer" "test")
                       (2 :off :extension "VK_KHR_push_descriptor" "test"))))
  (let* ((p-ban (vk-descriptor-plan :model 'isa.spirv::ad102 :bytes 64 :descriptors 1 :dynamic-ubos 1))
         (p-lim (vk-descriptor-plan :model 'isa.spirv::ad102 :bytes 256 :descriptors 64 :dynamic-ubos 16 :sets 1))
         (rej-ban (mapcar (lambda (e) (cons (getf e :tier) (getf e :reason))) (getf p-ban :rejected)))
         (rej-lim (mapcar (lambda (e) (cons (getf e :tier) (getf e :reason))) (getf p-lim :rejected))))
    (assert (eq (cdr (assoc :descriptor-buffer rej-ban)) :driver-banned))
    (assert (eq (cdr (assoc :push-descriptor rej-ban)) :driver-banned))
    (assert (eq (getf p-ban :best) :push-constants))
    ;; Exceeding maxPushConstantsSize (128) and maxDescriptorSetUniformBuffersDynamic (8) falls back to :descriptor-set
    (assert (eq (cdr (assoc :push-constants rej-lim)) :limit-exceeded))
    (assert (eq (cdr (assoc :dynamic-ubo rej-lim)) :limit-exceeded))
    (assert (eq (getf p-lim :best) :descriptor-set))
    (format t "banned-best=~(~A~) limit-exceeded-best=~(~A~)~%"
            (getf p-ban :best) (getf p-lim :best))))

;; 3. Test-local DEFCOSTMODEL + DEFVKCOST for GPL fast-link & Shader Objects pricing in vk-state-change-plan
(defcostmodel test-gpl-gpu :isa :spirv :role :gpu :unit :fadd
  :doc "test-local GPU model with DEFVKCOST fits for GPL fast-link and Shader Objects"
  :props (:warp 32)
  :rows ((:fadd (:x 4 1 nil nil :listed))))

(defvkcost test-gpl-gpu "vkCmdSetViewport" "alternate values [trivial dynamic]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 2.5 0.0)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 19.0 0.0))))
(defvkcost test-gpl-gpu "vkCmdBindPipeline" "graphics, switch shaders trivial<->medium, +draw(3, 1px) [trivial|medium]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 45.0 0.0)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 148.5 0.0))))
(defvkcost test-gpl-gpu "vkCreateGraphicsPipelines" "cold"
  :gpu nil
  :cpu (:points 1 :resid 0.000 :terms ((:a 3200000.0 0.0))))
(defvkcost test-gpl-gpu "vkCreateGraphicsPipelines" "cached"
  :gpu nil
  :cpu (:points 1 :resid 0.000 :terms ((:a 95000.0 0.0))))
(defvkcost test-gpl-gpu "vkCreateGraphicsPipelines" "GPL fast-link"
  :gpu nil
  :cpu (:points 1 :resid 0.000 :terms ((:a 18000.0 0.0))))
(defvkcost test-gpl-gpu "vkCreateShadersEXT" "cold"
  :gpu nil
  :cpu (:points 1 :resid 0.000 :terms ((:a 1800000.0 0.0))))
(defvkcost test-gpl-gpu "vkCreateShadersEXT" "binary"
  :gpu nil
  :cpu (:points 1 :resid 0.000 :terms ((:a 42000.0 0.0))))
(defvkcost test-gpl-gpu "vkCmdBindShadersEXT" "graphics, switch shaders [trivial]"
  :gpu (:points 1 :resid 0.000 :terms ((:a 45.0 0.0)))
  :cpu (:points 1 :resid 0.000 :terms ((:a 135.0 0.0))))

(dolist (m '(test-gpl-gpu isa.spirv::generic-gpu))
  (let* ((*vk-cost-hook* (or (vk-cost-hook-from-model m) *vk-cost-hook*))
         (*driver-bans* nil)
         (p-dyn (vk-state-change-plan '((raster cull-mode))
                                      :dynamic '("VK_DYNAMIC_STATE_CULL_MODE")
                                      :pipeline-cached nil :model m))
         (p-sw  (vk-state-change-plan '((raster cull-mode))
                                      :pipeline-cached t :model m))
         (p-mono (vk-state-change-plan '((raster cull-mode))
                                       :pipeline-cached nil :model m))
         (p-gpl (vk-state-change-plan '((raster cull-mode))
                                      :pipeline-cached nil :gpl t :model m))
         (p-so  (vk-state-change-plan '((raster cull-mode))
                                      :pipeline-cached nil :shader-objects t :model m))
         (p-both (vk-state-change-plan '((raster cull-mode))
                                       :pipeline-cached nil :gpl t :shader-objects t :model m)))
    (assert (eq (getf p-mono :pipeline) :create))
    (assert (eq (getf p-gpl :pipeline) :gpl-link))
    (assert (eq (getf p-so :pipeline) :shader-object))
    (assert (eq (getf p-both :pipeline) :gpl-link))
    ;; Strict cost hierarchy: dynamic < cached switch < GPL fast-link < shader object < monolithic cold create
    (assert (< (getf p-dyn :cost) (getf p-sw :cost)))
    (assert (< (getf p-sw :cost) (getf p-gpl :cost)))
    (assert (< (getf p-gpl :cost) (getf p-so :cost)))
    (assert (< (getf p-so :cost) (getf p-mono :cost)))
    (format t "state ~(~A~): dyn=~D sw=~D gpl=~D so=~D mono=~D~%"
            m (getf p-dyn :cost) (getf p-sw :cost)
            (getf p-gpl :cost) (getf p-so :cost) (getf p-mono :cost))))

;; 4. Banning GPL causes :gpl + :shader-objects to select :shader-object
(let* ((*vk-cost-hook* (vk-cost-hook-from-model 'test-gpl-gpu))
       (*driver-bans* '((1 :off :extension "VK_EXT_graphics_pipeline_library" "test")))
       (p (vk-state-change-plan '((raster cull-mode))
                                :pipeline-cached nil :gpl t :shader-objects t
                                :model 'test-gpl-gpu)))
  (assert (eq (getf p :pipeline) :shader-object))
  (format t "gpl-banned-fallback=~(~A~)~%" (getf p :pipeline)))
