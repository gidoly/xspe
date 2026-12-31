;;;; cost.lisp - what Vulkan commands cost, and the cheapest way to make a state change.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Every command has a cost class; *VK-COST-CLASSES* gives each class a
;;;; relative cost (the unit is one dynamic-state command recorded into a
;;;; command buffer). The numbers are rough, and meant to be tuned per
;;;; driver: *VK-COST-HOOK*, when set, is called as (hook command class
;;;; default) and returns the cost to use.
;;;;
;;;;   :dynamic   vkCmdSet*: a few words in the command buffer
;;;;   :bind      vertex, index and descriptor binds
;;;;   :draw      draws, clears, copies (actions)
;;;;   :pipeline  vkCmdBindPipeline: the GPU's whole state block reloads
;;;;   :pass      begin/end rendering: attachment loads, stores, barriers
;;;;   :create    vkCreateGraphicsPipelines: shader compilation, milliseconds
;;;;   :other     everything else
;;;;
;;;; A DEFINSN's (:cost class) wins; otherwise the class follows from the
;;;; registry: vkCmdBind* is :bind, a command of a dynamic state :dynamic,
;;;; vkCreate*Pipelines :create, a render pass begin/end :pass, a command
;;;; whose tasks include action :draw.
;;;;
;;;; VK-STATE-CHANGE-PLAN is the decision the RSX translation makes for each
;;;; state change: given the fields that change and the dynamic states of the
;;;; bound pipeline, the cheapest commands that make the change, or a
;;;; pipeline switch (and, if no cached pipeline has the new state, a
;;;; pipeline creation).

(in-package :isa.vk)

(defparameter *vk-cost-classes*
  '((:dynamic . 1) (:bind . 2) (:draw . 4) (:other . 4) (:pipeline . 25) (:pass . 60) (:create . 100000)))

(defvar *vk-cost-hook* nil "nil, or a function (command class default-cost) -> cost")

(defun vk-dynamic-command-p (name)
  (let ((key (vk-key name)))
    (some (lambda (d) (string= (vk-key (cdr d)) key)) (vk-dynamic-list))))

(defun vk-cost-class (name)
  (let* ((c (vk-find-command name)) (n (vkc-name c)) (tasks (or (vkc-tasks c) "")))
    (flet ((starts (prefix) (and (>= (length n) (length prefix)) (string= prefix (subseq n 0 (length prefix))))))
      (or (vk-fact c :cost)
          (cond ((string= n "vkCmdBindPipeline") :pipeline)
                ((starts "vkCmdBind") :bind)
                ((vk-dynamic-command-p n) :dynamic)
                ((and (starts "vkCreate") (search "Pipelines" n)) :create)
                ((or (starts "vkCmdBeginRender") (starts "vkCmdEndRender")) :pass)
                ((search "action" tasks) :draw)
                (t :other))))))

(defun vk-cost (name)
  "the relative cost of one call of command NAME"
  (let* ((class (vk-cost-class name))
         (default (or (cdr (assoc class *vk-cost-classes*)) 4)))
    (if *vk-cost-hook* (funcall *vk-cost-hook* (vkc-name (vk-find-command name)) class default) default)))

(defun vk-measured-command-ns (model command &key group counts)
  "Measured CPU+GPU time in nanoseconds for Vulkan COMMAND under MODEL (DEFVKCOST),
   or nil when MODEL has no positive measurement for it."
  (let* ((cpu (cost-command-price model command :group group :counts counts :metric :cpu))
         (gpu (cost-command-price model command :group group :counts counts :metric :gpu))
         (sum (+ (if (and (numberp cpu) (> cpu 0)) cpu 0.0d0)
                 (if (and (numberp gpu) (> gpu 0)) gpu 0.0d0))))
    (and (> sum 0.0d0) sum)))

(defun vk-cost-hook-from-model (&optional (model *cost-gpu*))
  "Build a *VK-COST-HOOK* closure that prices Vulkan commands from MODEL's measured
   DEFVKCOST fits normalized to one dynamic-state command (vkCmdSetViewport / vkCmdSetScissor).
   Returns nil when MODEL has no DEFVKCOST fits or no dynamic-state baseline; unmeasured
   commands fall back to *VK-COST-CLASSES*'s DEFAULT."
  (let ((m (and model (find-cost-model model nil))))
    (when (and m (costm-commands m))
      (let ((dyn-ns (or (vk-measured-command-ns m "vkCmdSetViewport")
                        (vk-measured-command-ns m "vkCmdSetScissor")
                        (vk-measured-command-ns m "vkCmdSetDepthTestEnable"))))
        (when (and dyn-ns (> dyn-ns 0.0d0))
          (lambda (command class default)
            (let ((ns (cond
                        ((string= command "vkCmdBindPipeline")
                         (or (vk-measured-command-ns m "vkCmdBindPipeline"
                                                     :group "graphics, switch shaders trivial<->medium, +draw(3, 1px) [trivial|medium]")
                             (vk-measured-command-ns m "vkCmdBindPipeline")))
                        ((or (string= command "vkCmdBeginRendering")
                             (string= command "vkCmdEndRendering"))
                         (let ((pair (or (vk-measured-command-ns m "vkCmdBeginRendering+End"
                                                                 :group "1 color rgba8 + depth d32 1024, load/store")
                                         (vk-measured-command-ns m "vkCmdBeginRendering+End"))))
                           (and pair (/ pair 2.0d0))))
                        ((string= command "vkCmdDraw")
                         (or (vk-measured-command-ns m "vkCmdDraw"
                                                     :group "trivial, blend off, depth off"
                                                     :counts '(:vertices 3 :pixels 1))
                             (vk-measured-command-ns m "vkCmdDraw")))
                        ((string= command "vkCreateGraphicsPipelines")
                         (or (vk-measured-command-ns m "vkCreateGraphicsPipelines" :group "cold")
                             (vk-measured-command-ns m "vkCreateGraphicsPipelines")))
                        ((string= command "vkCmdBindShadersEXT")
                         (or (vk-measured-command-ns m "vkCmdBindShadersEXT"
                                                     :group "graphics, switch shaders [trivial]")
                             (vk-measured-command-ns m "vkCmdBindShadersEXT")))
                        (t
                         (vk-measured-command-ns m command)))))
              (declare (ignore class))
              (if (and ns (> ns 0.0d0))
                  (max 1 (round (/ ns dyn-ns)))
                  default))))))))

(defun vk-model-dyn-ns (model)
  "Dynamic-state baseline in nanoseconds for MODEL, or nil when unmeasured."
  (and model (costm-commands model)
       (or (vk-measured-command-ns model "vkCmdSetViewport")
           (vk-measured-command-ns model "vkCmdSetScissor")
           (vk-measured-command-ns model "vkCmdSetDepthTestEnable"))))

(defun vk-pipeline-op-cost (model command group default)
  "Cost of pipeline/shader COMMAND (GROUP) normalized to one dynamic-state command
   under MODEL's DEFVKCOST fits, falling back to DEFAULT when unmeasured."
  (let* ((m (and model (find-cost-model model nil)))
         (dyn-ns (vk-model-dyn-ns m))
         (ns (and m (costm-commands m)
                  (or (and group (vk-measured-command-ns m command :group group))
                      (vk-measured-command-ns m command)))))
    (if (and ns (> ns 0.0d0) dyn-ns (> dyn-ns 0.0d0))
        (max 1 (round (/ ns dyn-ns)))
        default)))

(defun vk-descriptor-tier-banned-p (ext feat cmd)
  (or (and ext (driver-banned :extension ext))
      (and feat (driver-banned :feature feat))
      (and cmd (driver-banned :command cmd))))

(defun vk-descriptor-plan (&key (model *cost-gpu*) (bytes 64) (descriptors 1)
                                (dynamic-ubos 1) (sets 1) (images 0) (ssbos 0)
                                (updates 0) without (extensions nil extensions-p))
  "Price Vulkan descriptor tiers (:push-constants, :descriptor-buffer, :push-descriptor,
   :dynamic-ubo, :descriptor-set) in picoseconds from MODEL's DEFVKCOST fits, respecting
   driver bans (DRIVER-BANNED) and hardware limits (VK-LIMIT-VALUE), with generic fallbacks
   when MODEL is unmeasured. Returns (:best tier :cost-ps n :model name :measured bool
   :tiers (...) :rejected (...))."
  (let* ((m (and model (find-cost-model model nil)))
         (has-fits (and m (not (null (costm-commands m)))))
         (max-pc (or (vk-limit-value 'max-push-constants-size) 128))
         (max-pd (or (vk-limit-value 'max-push-descriptors) 32))
         (max-dyn-ubo (or (vk-limit-value 'max-descriptor-set-uniform-buffers-dynamic) 8))
         (avail nil)
         (rejected nil))
    (labels ((ext-available-p (ext)
               (cond
                 ((null ext) t)
                 (extensions-p (not (null (member ext extensions :test #'string=))))
                 ((eq *vk-limits-source* :device) (vk-extension-p ext))
                 (t t)))
             (excluded-p (ext cmd)
               (or (and ext (member ext without :test #'string=))
                   (and cmd (member cmd without :test #'string=))))
             (price-ps (ns fallback-ps)
               (if (and ns (> ns 0.0d0))
                   (values (max 1 (round (* ns 1000.0d0))) t)
                   (values fallback-ps nil)))
             (add-tier (tier cmd ext feat limit-ok cost-ps measured-p)
               (let* ((reqs (and ext (list ext)))
                      (reason (cond
                                ((vk-descriptor-tier-banned-p ext feat cmd) :driver-banned)
                                ((excluded-p ext cmd) :excluded)
                                ((not (ext-available-p ext)) :missing-extension)
                                ((not limit-ok) :limit-exceeded)
                                (t nil)))
                      (entry (list :tier tier :cost-ps cost-ps :measured measured-p
                                   :available (null reason) :command cmd :requires reqs)))
                 (if reason
                     (push (append entry (list :reason reason)) rejected)
                     (push entry avail)))))
      ;; 1. :push-constants (inline constant bytes only; no images/SSBOs)
      (let* ((ns (and has-fits
                      (or (vk-measured-command-ns m "vkCmdPushConstants"
                                                  :group "alone" :counts (list :bytes bytes))
                          (vk-measured-command-ns m "vkCmdPushConstants"
                                                  :counts (list :bytes bytes)))))
             (limit-ok (and (<= bytes max-pc) (zerop images) (zerop ssbos))))
        (multiple-value-bind (ps meas) (price-ps ns (+ 15000 (* (max 0 bytes) 80)))
          (add-tier :push-constants "vkCmdPushConstants" nil "pushConstants" limit-ok ps meas)))
      ;; 2. :descriptor-buffer (VK_EXT_descriptor_buffer)
      (let* ((ns (and has-fits
                      (or (vk-measured-command-ns m "vkCmdBindDescriptorBuffersEXT+Offsets"
                                                  :group "bind buffers + set offsets [trivial]")
                          (vk-measured-command-ns m "vkCmdBindDescriptorBuffersEXT+Offsets")))))
        (multiple-value-bind (ps meas) (price-ps ns 16000)
          (add-tier :descriptor-buffer "vkCmdBindDescriptorBuffersEXT"
                    "VK_EXT_descriptor_buffer" "descriptorBuffer" t ps meas)))
      ;; 3. :push-descriptor (VK_KHR_push_descriptor)
      (let* ((ns (and has-fits
                      (or (vk-measured-command-ns m "vkCmdPushDescriptorSetKHR"
                                                  :group "1 UBO, alternate offsets [trivial]")
                          (vk-measured-command-ns m "vkCmdPushDescriptorSetKHR"))))
             (limit-ok (<= descriptors max-pd)))
        (multiple-value-bind (ps meas) (price-ps ns 18000)
          (add-tier :push-descriptor "vkCmdPushDescriptorSetKHR"
                    "VK_KHR_push_descriptor" "pushDescriptor" limit-ok ps meas)))
      ;; 4. :dynamic-ubo (vkCmdBindDescriptorSets with dynamic uniform buffer offsets)
      (let* ((ns (and has-fits
                      (or (vk-measured-command-ns m "vkCmdBindDescriptorSets"
                                                  :group "1 set, one dynamic UBO offset, alternate offsets [trivial]")
                          (vk-measured-command-ns m "vkCmdBindDescriptorSets"
                                                  :group "alone" :counts (list :sets (max 1 sets))))))
             (limit-ok (<= dynamic-ubos max-dyn-ubo)))
        (multiple-value-bind (ps meas) (price-ps ns 24000)
          (add-tier :dynamic-ubo "vkCmdBindDescriptorSets" nil nil limit-ok ps meas)))
      ;; 5. :descriptor-set (preallocated or updated VkDescriptorSet)
      (let* ((ns (and has-fits
                      (or (vk-measured-command-ns m "vkCmdBindDescriptorSets"
                                                  :group "alone" :counts (list :sets (max 1 sets)))
                          (vk-measured-command-ns m "vkCmdBindDescriptorSets"))))
             (update-ps (* (max 0 updates) 15000)))
        (multiple-value-bind (base-ps meas) (price-ps ns (* (max 1 sets) 30000))
          (add-tier :descriptor-set "vkCmdBindDescriptorSets" nil nil t (+ base-ps update-ps) meas))))
    (let* ((ranked (stable-sort (nreverse avail) #'< :key (lambda (e) (getf e :cost-ps))))
           (best (first ranked)))
      (list :best (and best (getf best :tier))
            :cost-ps (and best (getf best :cost-ps))
            :model (and m (costm-name m))
            :measured (and best (getf best :measured))
            :tiers ranked
            :rejected (nreverse rejected)))))

(defun vk-field-writers (group field)
  "the commands with semantics whose DEFINSN assigns (gs GROUP ... FIELD)"
  (let ((key (list (symbol-name group) (symbol-name field))) (out nil))
    (dolist (c *vk-command-list* (nreverse out))
      (when (member key (mapcar (lambda (w) (mapcar #'symbol-name w)) (vk-fact c :writes)) :test #'equal)
        (push (vkc-name c) out)))))

(defun vk-command-dynamic-state (name)
  "the VK_DYNAMIC_STATE_ that lets command NAME override a pipeline, or nil"
  (car (find (vk-key name) (vk-dynamic-list) :key (lambda (d) (vk-key (cdr d))) :test #'string=)))

;; Where a field that changes goes:
;;   a dynamic-state command   when the bound pipeline enables its state
;;   a plain state command     a command with no dynamic state (an
;;                             extension's, like vkCmdSetPrimitiveRestartIndexEXT),
;;                             when the device has it (:COMMANDS)
;;   a bind                    binding fields (buffers, sets)
;;   a pass restart            fields only vkCmdBeginRendering sets (the
;;                             attachments and the render area): end the
;;                             rendering and begin it again
;;   a pipeline                fields pipeline creation sets
;;   the shader key            fields no Vulkan object holds, outside the
;;                             vertex input (alpha test, shade model, point
;;                             size): they select the shaders, so a pipeline too
;;   the data                  such fields of the vertex input (a programmable
;;                             restart index): the vertex or index data is
;;                             converted when it is uploaded

(defun vk-pipeline-field-p (gf)
  "does pipeline creation set field GF (group field)?"
  (member (mapcar #'symbol-name gf) (mapcar (lambda (w) (mapcar #'symbol-name w)) *vk-pipeline-writes*)
          :test #'equal))

(defun vk-state-command-p (name)
  "a state command outside every dynamic state (it never interacts with a pipeline)?"
  (and (not (vk-command-dynamic-state name))
       (member (vk-cost-class name) '(:other :dynamic))
       (search "state" (or (vkc-tasks (vk-find-command name)) ""))))

(defun vk-state-change-plan (fields &key dynamic (pipeline-cached t) commands
                                         gpl shader-objects (model *cost-gpu*))
  "FIELDS: ((group field) ...) that change; DYNAMIC: the VK_DYNAMIC_STATE_
   names the bound pipeline enables; PIPELINE-CACHED: whether a pipeline
   with the new baked state exists; COMMANDS: the state commands outside
   dynamic states the device has (extensions); GPL: when true, consider
   VK_EXT_graphics_pipeline_library fast-link against monolithic creation;
   SHADER-OBJECTS: when true, consider VK_EXT_shader_object against pipeline
   creation/binding. -> (:cost n :commands (names...) :pipeline nil, :switch,
   :create, :gpl-link or :shader-object :pass nil or :restart :shader-key
   (fields) :data (fields)). Each field goes to its cheapest allowed writer;
   a baked field that no enabled dynamic state covers needs a pipeline switch."
  (let ((commands-out nil) (pipeline nil) (pass nil) (shader-key nil) (data nil))
    (dolist (gf fields)
      (let ((f (gfx-find-field (first gf) (second gf))))
        (unless (gff-cache f)
          (let* ((all (vk-field-writers (first gf) (second gf)))
                 (writers (remove-if-not
                           (lambda (c)
                             (and (not (member (vk-cost-class c) '(:pipeline :create :pass)))
                                  (or (gff-binding f)
                                      (let ((d (vk-command-dynamic-state c)))
                                        (if d
                                            (member d dynamic :test #'string-equal)
                                            (and (vk-state-command-p c)
                                                 (member c commands :test #'string-equal)))))))
                           all))
                 (best (car (stable-sort (copy-list writers) #'< :key #'vk-cost)))
                 (pipeline-needed (if pipeline-cached :switch :create)))
            (cond (best
                   (unless (some (lambda (w) (member w commands-out :test #'string=)) writers) ; already chosen
                     (push best commands-out)))
                  ((and all (every (lambda (c) (eq (vk-cost-class c) :pass)) all))
                   (setq pass :restart))
                  ((vk-pipeline-field-p gf)
                   (setq pipeline pipeline-needed))
                  ((eq (gff-part f) :vertex-input)
                   (push gf data))
                  (t
                   (push gf shader-key)
                   (setq pipeline pipeline-needed)))))))
    (setq commands-out (nreverse commands-out))
    (let ((pipe-cost
            (case pipeline
              (:switch (vk-cost "vkCmdBindPipeline"))
              (:create
               (let* ((mono-cost (+ (vk-cost "vkCmdBindPipeline")
                                    (vk-cost "vkCreateGraphicsPipelines")))
                      (best-kind :create)
                      (best-cost mono-cost))
                 (when (and gpl (not (driver-banned :extension "VK_EXT_graphics_pipeline_library")))
                   (let ((gpl-cost (+ (vk-cost "vkCmdBindPipeline")
                                      (vk-pipeline-op-cost model "vkCreateGraphicsPipelines"
                                                           "GPL fast-link" 850))))
                     (when (< gpl-cost best-cost)
                       (setq best-kind :gpl-link best-cost gpl-cost))))
                 (when (and shader-objects (not (driver-banned :extension "VK_EXT_shader_object")))
                   (let* ((bind-cost (vk-pipeline-op-cost model "vkCmdBindShadersEXT"
                                                          "graphics, switch shaders [trivial]" 9))
                          (create-cost (if shader-key
                                           (vk-pipeline-op-cost model "vkCreateShadersEXT" "cold" 80000)
                                           (vk-pipeline-op-cost model "vkCreateShadersEXT" "binary" 2000)))
                          (so-cost (+ bind-cost create-cost)))
                     (when (< so-cost best-cost)
                       (setq best-kind :shader-object best-cost so-cost))))
                 (setq pipeline best-kind)
                 best-cost))
              (t 0))))
      (list :cost (+ (reduce #'+ (mapcar #'vk-cost commands-out) :initial-value 0)
                     pipe-cost
                     (if pass (+ (vk-cost "vkCmdEndRendering") (vk-cost "vkCmdBeginRendering")) 0))
            :commands commands-out :pipeline pipeline :pass pass
            :shader-key (nreverse shader-key) :data (nreverse data)))))

;;; ---- operations ------------------------------------------------------------------------------------
;;;
;;; The graphics machine's operations (DEFGFXOP: draw, clear, flip...) are
;;; matched to the commands whose DEFINSN calls them: vkCmdDraw is
;;; (gfx-draw gfx direct vertex-count instance-count first-vertex 0
;;; first-instance), so it makes a draw whose kind is direct and whose
;;; vertex offset is 0, the rest given by its parameters. VK-OP-PLAN picks
;;; the cheapest command that makes a given operation; an operation no
;;; command makes (flip) is the presenter's own, at run time.

(defun vk-op-constant (form)
  "FORM's value when it is a constant (a number, a GFX-CODE), else :free"
  (cond ((numberp form) form)
        ((and (consp form) (eq (car form) 'gfx-code)) (gfx-enum-code (second form) (third form)))
        (t :free)))

(defun vk-op-calls (op body)
  "the calls of operation OP in BODY: each its argument forms (the state's left out)"
  (let ((fn (gop-fn op)) (out nil))
    (labels ((walk (x)
               (when (consp x)
                 (when (eq (car x) fn) (push (cddr x) out))
                 (mapc #'walk x))))
      (walk body))
    (nreverse out)))

(defun vk-op-commands (name)
  "the commands that make operation NAME: ((command (param value ...)) ...), each call of the
   operation in a command's DEFINSN, with the parameters it fixes (constants) and their values"
  (let ((op (gfx-op name)) (out nil))
    (dolist (c *vk-command-list* (nreverse out))
      (when (vkc-insn c)
        (dolist (args (vk-op-calls op (insn-body (vkc-insn c))))
          (push (list (vkc-name c)
                      (loop for p in (gop-params op) for a in args
                            for v = (vk-op-constant a)
                            unless (eq v :free) append (list (intern (symbol-name (first p)) :keyword) v)))
                out))))))

(defparameter *vk-format-op-uses*
  '(("TEXEL" :texture :shadow) ("VERTEX-ELEMENT" :vertex) ("WRITE-BACK" :color :depth))
  "the format primitives (src/isa/vk/format.lisp) and the plan uses each is matched for")

(defun vk-format-op-plan (name format use)
  "the host plan of format primitive NAME for guest FORMAT (a code) and USE (its first by default)"
  (let* ((uses (cdr (assoc (symbol-name name) *vk-format-op-uses* :test #'string=)))
         (use (or use (first uses)))
         (g (texfmt-find format nil)))
    (unless (member use uses)
      (error "~A is matched for ~{~S~^ and ~}, not ~S" name uses use))
    (let ((p (and g (vk-plan g use))))
      (if p
          (list :op name :format format :use use :host (tf-name (getf p :host)) :transform (getf p :transform)
                :cost (texfmt-cost p))
          (list :op name :format format :use use :host nil)))))

(defun vk-command-inputs (name)
  "the commands that make the objects command NAME's parameters name (its DEFINSN's :inputs)"
  (vk-fact name :inputs))

(defun vk-plan-cost (name)
  "what making an operation with command NAME costs: the command, and the commands that make its inputs"
  (+ (vk-cost name) (reduce #'+ (mapcar #'vk-cost (vk-command-inputs name)) :initial-value 0)))

(defun vk-command-extension (name)
  "the extension command NAME needs, or NIL for a command of a core version up to the build's
   (*VK-LIMITS-API*). A command of a later core version is there by the first extension of the registry
   that has it, under any of its names: vkCmdPushDescriptorSet of 1.4 by \"VK_KHR_push_descriptor\" on 1.3"
  (let* ((c (vk-find-command name)) (in (vkc-in c)))
    (cond ((string= in "registry") (error "~A: no feature or extension of the registry requires it" name))
          ((vk-core-provider-p in) nil)
          ((not (search "_VERSION_" in)) in)
          (t (let ((p (find-if (lambda (p)
                                 (and (eq (getf (second p) :kind) :extension)
                                      (some (lambda (n) (eq (vk-find-command n nil) c)) (getf (second p) :provides))))
                               *vk-providers* :from-end t))) ; the newest is first
               (if p (first p)
                   (error "~A is of ~A, the build targets Vulkan ~A, and no extension has it" name in *vk-limits-api*)))))))

(defun vk-command-requires (name)
  "the extensions command NAME, or one of its inputs, needs (\"VK_KHR_push_descriptor\"), none for a core
   command of the build's version"
  (remove-duplicates (remove nil (mapcar #'vk-command-extension (cons name (vk-command-inputs name))))
                     :test #'string=))

(defun vk-op-plans (name &rest values)
  "every command that makes operation NAME with the parameter VALUES given (:param value ...),
   cheapest first: ((:op name :command c :cost n :fixes (...) :requires (extension ...)) ...).
   The cost holds the commands that make the command's inputs (VK-PLAN-COST)"
  (let ((out nil))
    (dolist (m (vk-op-commands name))
      (when (loop for (k v) on values by #'cddr
                  always (let ((fixed (getf (second m) k :free))) (or (eq fixed :free) (eql fixed v))))
        (unless (find (first m) out :key (lambda (p) (getf p :command)) :test #'string=)
          (push (list :op name :command (first m) :cost (vk-plan-cost (first m)) :fixes (second m)
                      :requires (vk-command-requires (first m)))
                out))))
    (stable-sort (nreverse out) #'< :key (lambda (p) (getf p :cost)))))

(defun vk-op-plan (name &rest values)
  "the cheapest command that makes operation NAME with the parameter VALUES given
   (:param value ...): one that fixes none of them otherwise. -> (:op name :command c
   :cost n :fixes (...) :requires (...)), or (:op name :command nil :host :presenter) when
   no command makes it: the presenter's run time does. A format primitive (texel,
   vertex-element, write-back: :format code [:use u]) is matched by the format plans
   (VK-FORMAT-OP-PLAN). :WITHOUT (command or extension ...) leaves out the commands a
   device has not, or that need such an extension"
  (when (assoc (symbol-name name) *vk-format-op-uses* :test #'string=)
    (return-from vk-op-plan (vk-format-op-plan name (getf values :format) (getf values :use))))
  (let* ((without (getf values :without))
         (values (loop for (k v) on values by #'cddr unless (eq k :without) append (list k v)))
         (best (find-if (lambda (p)
                          (not (or (member (getf p :command) without :test #'string=)
                                   (intersection (getf p :requires) without :test #'string=))))
                        (apply #'vk-op-plans name values))))
    (or best (list :op name :command nil :host :presenter))))

;;; ---- the plan at run time ---------------------------------------------------------------------------
;;;
;;; A device has some commands and extensions, and its driver table (the presenter's) can turn
;;; some off. VK-OP-CASE makes an operation with the cheapest of its plans the device takes: the
;;; plans are ranked when the kit is built (VK-OP-PLANS), and each is tried in that order, as the
;;; device has the command and the extensions it needs (VK-ON: the presenter answers at run time).
;;; Each clause is (\"vkCommand\" form): the form that records the command (and its inputs). A
;;; clause whose command does not make the operation is an error; a plan with no clause is left out.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun vk-key-hash (key)
    "the FNV-1a hash (32 bits) of a key's name, as the presenter hashes it (vk_key_hash)"
    (cost-key-hash key)))

(defmacro vk-on (key)
  "1 when the device takes KEY (an extension, a command, a feature, a form: what the driver table
   names), else 0: the presenter's answer at run time (host-vk-on)"
  `(host-vk-on ,(vk-key-hash key)))

(defmacro vk-op-case (op (&rest values) &body clauses)
  "the cheapest plan of operation OP (with VALUES fixed) that the device takes, as its clause records it;
   OTHERWISE (a clause (t form)) when it takes none"
  (let* ((plans (apply #'vk-op-plans op values))
         (otherwise (cdr (assoc t clauses)))
         (named (remove t clauses :key #'car)))
    (dolist (c named)
      (unless (find (vk-key (car c)) plans :key (lambda (p) (vk-key (getf p :command))) :test #'string=)
        (error "vk-op-case ~(~a~): ~a does not make it (~{~a~^, ~})" op (car c)
               (mapcar (lambda (p) (getf p :command)) plans))))
    `(cond ,@(loop for p in plans
                   for c = (find (vk-key (getf p :command)) named :key (lambda (c) (vk-key (car c))) :test #'string=)
                   when c
                     collect `((and (= (vk-on ,(getf p :command)) 1)
                                    ,@(mapcar (lambda (e) `(= (vk-on ,e) 1)) (getf p :requires)))
                               ,@(cdr c)))
           (t ,@(or otherwise '(nil))))))

;;; ---- heterogeneous DAG placement, pass & barrier planner host models (src/core/passplan.lisp) ------
;;;
;;; Derived from *VK-COST-CLASSES* (:draw 4, :pass 60 = :begin 30 + :end 30), Vulkan 1.3 dynamic
;;; rendering / synchronization2 primitives, and host CPU + GPU execution domains:
;;;   - :vk      discrete PCIe GPU (:memory :device) paired with host :cpu (:memory :host), with
;;;              explicit host<->device upload/readback transfer latency + per-KiB PCIe bandwidth cost.
;;;   - :vk-tbdr unified-memory tile-based GPU (:memory :host) paired with host :cpu (:memory :host),
;;;              with low-latency zero-copy coherency and high on-chip tile load/store costs.

(define-pass-host :vk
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
                       :switch-cost 15 :async-with (:cpu :copy))
            (:compute  :memory :device :pass-capable nil
                       :ops (:dispatch :dispatch-indirect :copy :fill :resolve :write-back :shade-vp :shade-fp)
                       :base-cost 4 :op-cost ((:copy . 6) (:fill . 5))
                       :launch-cost 55000 :per-item-cost 1 :op-item-cost ((:copy . 0) (:fill . 0) (:shade-vp . 1) (:shade-fp . 1))
                       :switch-cost 15 :async-with (:cpu :copy))
            (:copy     :memory :device :pass-capable nil
                       :ops (:copy :fill :write-back)
                       :base-cost 3 :launch-cost 35000 :per-item-cost 0
                       :switch-cost 10 :async-with (:cpu :graphics :compute)))
  :transfers ((:host   :device :launch 25000 :per-kib 80  :domains (:copy :host))
              (:device :host   :launch 45000 :per-kib 90  :domains (:copy :host)))
  :pass-cost (:begin 30 :end 30 :load-ram 40 :store-ram 40 :load-clear 6
              :tile-read nil :pixel-interlock 12)
  :barriers ((:vk-barrier-color     :cost 16  :domains (:color))
             (:vk-barrier-depth     :cost 16  :domains (:depth))
             (:vk-barrier-tex       :cost 14  :domains (:texture))
             (:vk-barrier-shader    :cost 18  :domains (:shader))
             (:vk-barrier-vertex    :cost 12  :domains (:vertex))
             (:vk-barrier-transfer  :cost 14  :domains (:copy))
             (:vk-barrier-host      :cost 28  :domains (:host))
             (:vk-barrier-color-tex :cost 24  :domains (:color :texture))
             (:vk-barrier-depth-tex :cost 24  :domains (:depth :texture))
             (:vk-barrier-all       :cost 120 :domains (:all))))

(define-pass-host :vk-tbdr
  :architecture :tbdr
  :engines ((:cpu      :memory :host :pass-capable nil
                       :ops (:draw :clear :clear-masked :dispatch :copy :fill :resolve :write-back :flip :shade-vp :shade-fp)
                       :base-cost 20 :launch-cost 0 :per-item-cost 28
                       :op-item-cost ((:clear . 1) (:copy . 1) (:fill . 1) (:write-back . 1) (:shade-vp . 24) (:shade-fp . 28))
                       :switch-cost 0 :async-with (:graphics :compute :copy))
            (:graphics :memory :host :pass-capable t
                       :ops (:draw :draw-indirect :clear :clear-masked :copy :fill :resolve :write-back :flip :shade-vp :shade-fp)
                       :base-cost 4 :op-cost ((:copy . 8) (:fill . 6))
                       :launch-cost 18000 :per-item-cost 2 :op-item-cost ((:clear . 0) (:fill . 0) (:shade-vp . 2) (:shade-fp . 2))
                       :switch-cost 15 :async-with (:cpu :copy))
            (:compute  :memory :host :pass-capable nil
                       :ops (:dispatch :dispatch-indirect :copy :fill :resolve :write-back :shade-vp :shade-fp)
                       :base-cost 4 :op-cost ((:copy . 6) (:fill . 5))
                       :launch-cost 16000 :per-item-cost 2 :op-item-cost ((:copy . 0) (:fill . 0) (:shade-vp . 2) (:shade-fp . 2))
                       :switch-cost 15 :async-with (:cpu :copy))
            (:copy     :memory :host :pass-capable nil
                       :ops (:copy :fill :write-back)
                       :base-cost 3 :launch-cost 12000 :per-item-cost 0
                       :switch-cost 10 :async-with (:cpu :graphics :compute)))
  :pass-cost (:begin 80 :end 80 :load-ram 200 :store-ram 200 :load-clear 8
              :tile-read 6 :pixel-interlock nil)
  :barriers ((:vk-barrier-color     :cost 16  :domains (:color))
             (:vk-barrier-depth     :cost 16  :domains (:depth))
             (:vk-barrier-tex       :cost 14  :domains (:texture))
             (:vk-barrier-shader    :cost 18  :domains (:shader))
             (:vk-barrier-vertex    :cost 12  :domains (:vertex))
             (:vk-barrier-transfer  :cost 14  :domains (:copy))
             (:vk-barrier-host      :cost 28  :domains (:host))
             (:vk-barrier-color-tex :cost 24  :domains (:color :texture))
             (:vk-barrier-depth-tex :cost 24  :domains (:depth :texture))
             (:vk-barrier-all       :cost 120 :domains (:all))))

;;; ---- calibrated Vulkan pass-host derivation (DEFCOSTMODEL + DEFVKCOST + live probes) -------------
;;;
;;; Derives a DEFINE-PASS-HOST specification directly in physical picoseconds from the
;;; selected GPU model's measured DEFVKCOST fits and :fadd-fs, the CPU model's kind costs
;;; and clock, and optional live %CPU-PROBE / %GPU-PROBE measurements (zero hand-tuned
;;; per-card passplan tables).

(defun vk-pass-cpu-mhz (cpu-model cpu-mhz cpu-probe)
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

(defun vk-bar-upload-cap-bytes (&optional (model *cost-gpu*))
  "Declarative BAR1 host-visible VRAM upload ring cap in bytes for MODEL, or nil when uncapped."
  (gfx-bar-upload-cap-bytes model))

(defun vk-upload-ring-cap-bytes (&optional (model *cost-gpu*) (default (* 256 1024 1024)))
  "Derived Vulkan BAR upload ring cap in bytes for MODEL, defaulting to DEFAULT when uncapped."
  (gfx-upload-ring-cap-bytes model default))

(defun vk-derive-pass-host-props (&key (gpu-model *cost-gpu*) (cpu-model *cost-cpu*)
                                       cpu-mhz memory architecture link-mbps
                                       cpu-probe gpu-probe)
  "Derive a DEFINE-PASS-HOST property list in picoseconds from GPU-MODEL (DEFCOSTMODEL +
   DEFVKCOST), CPU-MODEL, and optional live CPU-PROBE / GPU-PROBE measurements."
  (let* ((gm (and gpu-model (find-cost-model gpu-model nil)))
         (gprops (and gm (costm-props gm)))
         (cm (and cpu-model (find-cost-model cpu-model nil)))
         (gp-ok (and gpu-probe (getf gpu-probe :ok)))
         (cp-ok (and cpu-probe (getf cpu-probe :ok)))
         (shared-p (or (eq memory :shared)
                       (and gp-ok (getf gpu-probe :uma))))
         (bar-cap (gfx-bar-upload-cap-bytes gm shared-p))
         (arch (or architecture (getf gprops :architecture) :imr))
         (gpu-mem (if shared-p :host :device))
         ;; CPU physical timing (ps)
         (mhz (vk-pass-cpu-mhz cpu-model cpu-mhz cpu-probe))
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
         ;; Queue submit fixed + per-CB slope (ns -> ps) from DEFVKCOST
         (submit-fixed-ns (and gm (costm-commands gm)
                               (or (cost-command-price gm "vkQueueSubmit" :group "empty"
                                                       :counts '(:command-buffers 0) :metric :cpu)
                                   (cost-command-price gm "vkQueueSubmit" :group "fill64"
                                                       :counts '(:command-buffers 0) :metric :cpu))))
         (submit-one-ns (and gm (costm-commands gm)
                             (or (cost-command-price gm "vkQueueSubmit" :group "empty"
                                                     :counts '(:command-buffers 1) :metric :cpu)
                                 (cost-command-price gm "vkQueueSubmit" :group "fill64"
                                                     :counts '(:command-buffers 1) :metric :cpu))))
         (submit-cb-ns (and (numberp submit-fixed-ns) (numberp submit-one-ns)
                            (> submit-one-ns submit-fixed-ns)
                            (- submit-one-ns submit-fixed-ns)))
         (submit-fixed-ps (max 1 (round (* (or submit-fixed-ns (if shared-p 2500.0d0 8000.0d0)) 1000.0d0))))
         (submit-cb-ps (max 1 (round (* (or submit-cb-ns 100.0d0) 1000.0d0))))
         ;; GPU launch & throughput timing (ps)
         (rt-ns (or (and gp-ok (integerp (getf gpu-probe :launch-fs)) (> (getf gpu-probe :launch-fs) 0)
                         (/ (getf gpu-probe :launch-fs) 1000000.0d0))
                    (and gm (costm-commands gm)
                         (cost-command-price gm "vkWaitForFences"
                                             :group "submit+wait round trip" :metric :cpu))
                    submit-one-ns
                    submit-fixed-ns
                    (if shared-p 20000.0d0 60000.0d0)))
         (launch-ps (max 1 (round (* (max rt-ns (or submit-one-ns 0.0d0)) 1000.0d0))))
         (copy-launch-ps (max 1 (round (* (or submit-one-ns (* rt-ns 0.6d0)) 1000.0d0))))
         (gpu-op-fs (or (and gp-ok (integerp (getf gpu-probe :op-fs)) (> (getf gpu-probe :op-fs) 0)
                             (getf gpu-probe :op-fs))
                        (and gprops (integerp (getf gprops :fadd-fs)) (> (getf gprops :fadd-fs) 0)
                             (getf gprops :fadd-fs))))
         ;; When neither probe nor :fadd-fs is available, derive per-item rate from vkCmdDispatch heavy slope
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
                                      (vk-measured-command-ns gm "vkCmdDraw"
                                                              :group "trivial, blend off, depth off"
                                                              :counts '(:vertices 3 :pixels 1)))))
                         (max 1 (round (* (or ns 50.0d0) 1000.0d0)))))
         (disp-base-ps (let ((ns (and gm (costm-commands gm)
                                      (vk-measured-command-ns gm "vkCmdDispatch"
                                                              :group "trivial"
                                                              :counts '(:groups-of-64 1)))))
                         (max 1 (round (* (or ns 50.0d0) 1000.0d0)))))
         (copy-base-ps (let ((ns (and gm (costm-commands gm)
                                      (vk-measured-command-ns gm "vkCmdCopyBuffer"
                                                              :group "src device-local"
                                                              :counts '(:bytes 0)))))
                         (max 1 (round (* (or ns 100.0d0) 1000.0d0)))))
         (switch-ps (let ((ns (and gm (costm-commands gm)
                                   (or (vk-measured-command-ns gm "vkCmdBindPipeline"
                                                               :group "graphics, switch shaders trivial<->medium, +draw(3, 1px) [trivial|medium]")
                                       (vk-measured-command-ns gm "vkCmdBindPipeline")))))
                      (max 1 (round (* (or ns 1500.0d0) 1000.0d0)))))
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
                      (list (list :host :device :launch (max 1 (round launch-ps 2))
                                  :per-kib per-kib-ps :domains '(:copy :host))
                            (list :device :host :launch launch-ps
                                  :per-kib per-kib-ps :domains '(:copy :host)))))
         ;; Render pass & barrier costs (ps) from DEFVKCOST
         (rp-load-ns (and gm (costm-commands gm)
                          (or (vk-measured-command-ns gm "vkCmdBeginRendering+End"
                                                      :group "1 color rgba8 + depth d32 1024, load/store")
                              (vk-measured-command-ns gm "vkCmdBeginRendering+End"))))
         (rp-clear-ns (and gm (costm-commands gm)
                           (vk-measured-command-ns gm "vkCmdBeginRendering+End"
                                                   :group "1 color rgba8 + depth d32 1024, clear/store")))
         (rp-half-ps (max 1 (round (* (or rp-load-ns 1000.0d0) 500.0d0))))
         (rp-clear-ps (if (and rp-clear-ns rp-load-ns (> rp-clear-ns rp-load-ns))
                          (max 1 (round (* (- rp-clear-ns rp-load-ns) 1000.0d0)))
                          (max 1 (round rp-half-ps 4))))
         (bar-xfer-ns (and gm (costm-commands gm)
                           (or (vk-measured-command-ns gm "vkCmdPipelineBarrier"
                                                       :group "buffer 256B transfer->transfer, sync1")
                               (vk-measured-command-ns gm "vkCmdPipelineBarrier"))))
         (bar-comp-ns (and gm (costm-commands gm)
                           (vk-measured-command-ns gm "vkCmdPipelineBarrier"
                                                   :group "buffer 64MiB transfer->compute, sync1")))
         (bar-all-ns (and gm (costm-commands gm)
                          (or (vk-measured-command-ns gm "vkCmdPipelineBarrier"
                                                      :group "memory all->all, sync1")
                              (vk-measured-command-ns gm "vkCmdPipelineBarrier"
                                                      :group "execution only all->all, sync1"))))
         ;; Merged vs unmerged barrier saving from DEFVKCOST "pair barrier+barrier"
         (bar-merge-save-ns
          (and gm (costm-commands gm)
               (or (let ((two (vk-measured-command-ns gm "pair barrier+barrier"
                                                      :group "idle: barrier t->t; barrier color->fragment (two calls)"))
                         (one (vk-measured-command-ns gm "pair barrier+barrier"
                                                      :group "idle: one barrier with both (merged)")))
                     (and two one (> two one) (- two one)))
                   (let ((two (vk-measured-command-ns gm "pair barrier+barrier"
                                                      :group "copy 64B; barrier t->t; barrier color->fragment (two calls)"))
                         (one (vk-measured-command-ns gm "pair barrier+barrier"
                                                      :group "copy 64B; one barrier with both (merged)")))
                     (and two one (> two one) (- two one))))))
         ;; Batched copy barrier saving from DEFVKCOST "reorder copies"
         (copy-reorder-save-ns
          (and gm (costm-commands gm)
               (or (let ((sep (vk-measured-command-ns gm "reorder copies"
                                                      :group "copy A 64B; barrier; copy B 64B; barrier"))
                         (bat (vk-measured-command-ns gm "reorder copies"
                                                      :group "copy A 64B; copy B 64B; barrier")))
                     (and sep bat (> sep bat) (- sep bat)))
                   (let ((sep (vk-measured-command-ns gm "reorder copies"
                                                      :group "copy A 4KiB; barrier; copy B 4KiB; barrier"))
                         (bat (vk-measured-command-ns gm "reorder copies"
                                                      :group "copy A 4KiB; copy B 4KiB; barrier")))
                     (and sep bat (> sep bat) (- sep bat))))))
         (bar-xfer-ps (max 1 (round (* (or bar-xfer-ns 1500.0d0) 1000.0d0))))
         (copy-reorder-save-ps (if copy-reorder-save-ns
                                   (max 1 (round (* copy-reorder-save-ns 1000.0d0)))
                                   bar-xfer-ps))
         (bar-comp-ps (max bar-xfer-ps (round (* (or bar-comp-ns (or bar-xfer-ns 2000.0d0)) 1000.0d0))))
         (bar-merge-save-ps (if bar-merge-save-ns
                                (max 0 (round (* bar-merge-save-ns 1000.0d0)))
                                (round bar-xfer-ps 2)))
         (bar-merged-ps (max bar-comp-ps (- (+ bar-comp-ps bar-xfer-ps) bar-merge-save-ps)))
         (bar-all-ps (max (* bar-comp-ps 2) (round (* (or bar-all-ns (* (or bar-xfer-ns 2000.0d0) 4.0d0)) 1000.0d0)))))
    (list :architecture arch
          :submit-cost (list :fixed submit-fixed-ps :per-cb submit-cb-ps)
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
                          :launch-cost launch-ps :submit-fixed-cost submit-fixed-ps :submit-cb-cost submit-cb-ps
                          :per-item-cost gpu-item-ps
                          :op-item-cost (list (cons :clear 0) (cons :fill 0)
                                              (cons :shade-vp gpu-item-ps) (cons :shade-fp gpu-item-ps))
                          :switch-cost switch-ps :async-with '(:cpu :copy))
                    (list :compute :memory gpu-mem :pass-capable nil
                          :ops '(:dispatch :dispatch-indirect :copy :fill :resolve :write-back :shade-vp :shade-fp)
                          :base-cost disp-base-ps :op-cost (list (cons :copy copy-base-ps) (cons :fill copy-base-ps))
                          :launch-cost launch-ps :submit-fixed-cost submit-fixed-ps :submit-cb-cost submit-cb-ps
                          :per-item-cost gpu-item-ps
                          :op-item-cost (list (cons :copy 0) (cons :fill 0)
                                              (cons :shade-vp gpu-item-ps) (cons :shade-fp gpu-item-ps))
                          :switch-cost switch-ps :async-with '(:cpu :copy))
                    (list :copy :memory gpu-mem :pass-capable nil
                          :local-capacity bar-cap
                          :ops '(:copy :fill :write-back)
                          :base-cost copy-base-ps :launch-cost copy-launch-ps
                          :submit-fixed-cost submit-fixed-ps :submit-cb-cost submit-cb-ps
                          :copy-reorder-save-cost copy-reorder-save-ps
                          :per-item-cost 0
                          :switch-cost (max 1 (round switch-ps 2)) :async-with '(:cpu :graphics :compute)))
          :transfers transfers
          :pass-cost (list :begin rp-half-ps :end rp-half-ps
                           :load-ram (* rp-half-ps 2) :store-ram (* rp-half-ps 2)
                           :load-clear rp-clear-ps
                           :tile-read (if (eq arch :tbdr) (max 1 (round rp-half-ps 4)) nil)
                           :pixel-interlock (if (eq arch :tbdr) nil (max 1 (round rp-half-ps 2))))
          :barriers (list (list :vk-barrier-color     :cost bar-comp-ps :domains '(:color))
                          (list :vk-barrier-depth     :cost bar-comp-ps :domains '(:depth))
                          (list :vk-barrier-tex       :cost bar-xfer-ps :domains '(:texture))
                          (list :vk-barrier-shader    :cost bar-comp-ps :domains '(:shader))
                          (list :vk-barrier-vertex    :cost bar-xfer-ps :domains '(:vertex))
                          (list :vk-barrier-transfer  :cost copy-reorder-save-ps :domains '(:copy))
                          (list :vk-barrier-host      :cost (* bar-comp-ps 2) :domains '(:host))
                          (list :vk-barrier-color-tex :cost bar-merged-ps :domains '(:color :texture))
                          (list :vk-barrier-depth-tex :cost bar-merged-ps :domains '(:depth :texture))
                          (list :vk-barrier-all       :cost bar-all-ps :domains '(:all))))))

(defun vk-register-calibrated-pass-host (host-name &rest args)
  "Derive and register calibrated pass-planner host HOST-NAME in core:*passplan-hosts*
   from GPU/CPU cost models and/or live silicon probes (see VK-DERIVE-PASS-HOST-PROPS)."
  (core::register-pass-host host-name (apply #'vk-derive-pass-host-props args))
  host-name)

(defun vk-active-pass-host (&optional (host-name :vk-calibrated) (gpu-model *cost-gpu*))
  "Return HOST-NAME registered via VK-REGISTER-CALIBRATED-PASS-HOST when GPU-MODEL has
   measured DEFVKCOST fits, or fall back to static :VK when GPU-MODEL has no fits."
  (let ((gm (and gpu-model (find-cost-model gpu-model nil))))
    (if (and gm (costm-commands gm))
        (vk-register-calibrated-pass-host host-name :gpu-model gpu-model)
        :vk)))
