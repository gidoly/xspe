;;;; wait.lisp - how the swapchain's and the fences' commands block: their waits in core's shared vocabulary (DEFAPICALL).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; docs/hostisa.md. The commands are the registry's (gen/cmds.lisp, from vk.xml); this file adds only what the
;;;; registry does not say: which return at once and give an event, which wait and on what, which poll, what the
;;;; device holds until when. The frame's solver (src/isel/hostisa.lisp) reads them as the command ISA of the
;;;; Vulkan present (src/hostisa/gpu/vk.lisp: (defhostisa vulkan :api :vk ...)), and the run time does them as
;;;; tools/ctil/resolute/vulkan/present.c's show_try and show_present do.
;;;;
;;;; Their CPU prices are cost models' measured fits (core's DEFVKCOST, COST-COMMAND-PRICE: :price (MODEL GROUP)):
;;;; resolved against *COST-GPU*'s DEFVKCOST fits first, falling back to lavapipe's
;;;; (src/isa/spirv/cost/mesa/lavapipe.lisp, measured on fbsd-srv on Xvfb) when *COST-GPU* is nil or lacks that
;;;; command's fit; :p99 is the 99th percentile of the same measure.

(in-package :isa.vk)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *vk-wait-specs* nil
    "((command . raw-props) ...) of every DEFVKWAIT declaration, in reverse registration order")
  (defvar *vk-wait-features* nil
    "((command . feature) ...) of Vulkan wait commands that require a device feature/capability")

  (defun vk-wait-try-model-price (model command groups &optional counts)
    "Measured CPU ns of Vulkan COMMAND under MODEL across candidate GROUPS (a string, list of strings, or nil),
     falling back to MODEL's median across all groups of COMMAND when none of GROUPS match.
     Returns (values model matched-group ns) or (values nil nil nil)."
    (let ((cm (and model (find-cost-model model nil))))
      (when (and cm (costm-commands cm))
        (let ((glist (cond ((null groups) nil)
                           ((stringp groups) (list groups))
                           (t groups))))
          (dolist (g glist)
            (let ((ns (cost-command-price model command :group g :counts counts :metric :cpu)))
              (when (and (numberp ns) (> ns 0))
                (return-from vk-wait-try-model-price (values model g ns)))))
          (let ((ns (cost-command-price model command :counts counts :metric :cpu)))
            (when (and (numberp ns) (> ns 0))
              (values model nil ns)))))))

  (defun vk-wait-parse-price-spec (spec)
    "Parse a DEFVKWAIT :price SPEC into (values groups fallback-model fallback-group).
     Supports (:groups (G ...) :fallback (MODEL GROUP) | nil) and legacy (MODEL GROUP)."
    (cond ((null spec) (values nil nil nil))
          ((and (consp spec) (keywordp (first spec)))
           (let ((fb (getf spec :fallback)))
             (values (getf spec :groups)
                     (and (consp fb) (first fb))
                     (and (consp fb) (second fb)))))
          ((consp spec)
           (values (and (second spec) (list (second spec))) (first spec) (second spec)))
          (t (values nil nil nil))))

  (defun vk-wait-price-resolve (command &key group (model *cost-gpu*) (fallback 'lavapipe) counts)
    "Resolve Vulkan COMMAND's CPU price against MODEL (*COST-GPU*) first, falling back to FALLBACK (lavapipe)
     when MODEL is nil or lacks COMMAND's fit. Returns (values resolved-model resolved-group cpu-ns)."
    (let* ((spec (getf (cdr (assoc command *vk-wait-specs* :test #'string=)) :price)))
      (multiple-value-bind (spec-groups spec-fb-model spec-fb-group) (vk-wait-parse-price-spec spec)
        (let* ((groups (or group spec-groups))
               (fb-model (if (and spec (consp spec) (keywordp (first spec)))
                             spec-fb-model
                             (or spec-fb-model fallback)))
               (fb-group (or spec-fb-group (and (stringp group) group))))
          (multiple-value-bind (m g ns) (vk-wait-try-model-price model command groups counts)
            (if ns
                (values m g ns)
                (multiple-value-bind (fm fg fns) (vk-wait-try-model-price fb-model command
                                                                          (or (and fb-group (list fb-group)) groups)
                                                                          counts)
                  (if fns
                      (values fm fg fns)
                      (if fb-model
                          (values fb-model fb-group nil)
                          (values nil nil nil))))))))))

  (defun vk-wait-cpu-ns (command &key (model *cost-gpu*) group counts (fallback 'lavapipe))
    "Measured CPU time in nanoseconds for Vulkan wait COMMAND under MODEL (*COST-GPU*),
     falling back to FALLBACK (lavapipe) when MODEL lacks COMMAND's fit, or nil if unmeasured."
    (multiple-value-bind (m g ns)
        (vk-wait-price-resolve command :group group :model model :fallback fallback :counts counts)
      (declare (ignore m g))
      ns))

  (defun vk-timeline-semaphore-available-p (&optional (facts :build))
    "Non-nil when Vulkan timeline semaphores are supported and not driver-banned.
     FACTS may be :build (build-time vk-limit-value / vk-extension-p), :dynamic, or a list of capability facts."
    (and (not (driver-banned :feature "timelineSemaphore"))
         (not (driver-banned :extension "VK_KHR_timeline_semaphore"))
         (cond ((eq facts :dynamic) t)
               ((eq facts :build)
                (or (and (gethash 'timeline-semaphore *vk-limits*)
                         (vk-limit-value 'timeline-semaphore))
                    (vk-extension-p "VK_KHR_timeline_semaphore")))
               ((listp facts)
                (and (or (member "timelineSemaphore" facts :test #'equal)
                         (member "VK_KHR_timeline_semaphore" facts :test #'equal)
                         (member :timeline-semaphore facts :test #'eq)
                         (member 'timeline-semaphore facts :test #'eq))
                     t))
               (t nil))))

  (defun vk-wait-feature (command)
    "Required Vulkan feature/capability for wait COMMAND, or nil."
    (cdr (assoc command *vk-wait-features* :test #'string=)))

  (defun vk-wait-available-p (command &optional (facts :build))
    "Non-nil when Vulkan wait COMMAND's capability requirements hold under FACTS and are not driver-banned."
    (let ((req (vk-wait-feature command)))
      (cond ((null req) t)
            ((eq req 'timeline-semaphore) (vk-timeline-semaphore-available-p facts))
            (t t))))

  (defun register-vk-wait (command props &optional (model *cost-gpu*))
    "Register Vulkan wait COMMAND in core's *API-CALLS*, resolving :price against MODEL (*COST-GPU*) first."
    (setq *vk-wait-specs*
          (cons (cons command props)
                (remove command *vk-wait-specs* :key #'car :test #'string=)))
    (let ((req (getf props :requires))
          (resolved nil))
      (setq *vk-wait-features*
            (if req
                (cons (cons command req)
                      (remove command *vk-wait-features* :key #'car :test #'string=))
                (remove command *vk-wait-features* :key #'car :test #'string=)))
      (loop for (k v) on props by #'cddr
            do (cond ((eq k :requires) nil)
                     ((eq k :price)
                      (multiple-value-bind (m g ns) (vk-wait-price-resolve command :model model)
                        (declare (ignore ns))
                        (when m
                          (setq resolved (append resolved (list :price (list m g)))))))
                     (t (setq resolved (append resolved (list k v))))))
      (register-api-call :vk command resolved)))

  (defun vk-wait-refresh-prices (&optional (model *cost-gpu*))
    "Re-resolve all DEFVKWAIT :price entries against MODEL (*COST-GPU*), falling back to lavapipe."
    (dolist (entry (reverse *vk-wait-specs*) model)
      (register-vk-wait (car entry) (cdr entry) model))))

(defmacro defvkwait (command &rest props)
  "DEFAPICALL :vk COMMAND, COMMAND checked against the registry, with :price parameterized on *COST-GPU*"
  (vk-find-command command)
  `(eval-when (:compile-toplevel :load-toplevel :execute)
     (register-vk-wait ,command ',props)))

;; the swapchain's next image: with timeout 0 an issue (VK_NOT_READY when none is free), the fence the event
;; that the image is the application's (the presentation engine may still read it until then)
(defvkwait "vkAcquireNextImageKHR"
  :kind :issue :operands ((swapchain :surface) (timeout :u64) (fence :fence)) :writes (swapchain) :gives acquired
  :price (:groups ("timeout 0, a fence") :fallback (lavapipe "timeout 0, a fence")) :p99 5586)
(defvkwait "vkWaitForFences"
  :kind :wait :takes acquired :on :fence
  :price (:groups ("signaled fence" "submit+wait round trip") :fallback nil))
(defvkwait "vkGetFenceStatus"
  :kind :poll :takes acquired
  :price (:groups ("signaled fence" "signalled") :fallback (lavapipe "signalled")) :p99 769)
;; Vulkan 1.2 / VK_KHR_timeline_semaphore: non-blocking counter poll and blocking wait.
;; Requires timelineSemaphore (unavailable or driver-banned devices fall back to fences).
(defvkwait "vkGetSemaphoreCounterValue"
  :kind :poll :operands ((semaphore :timeline)) :takes done
  :requires timeline-semaphore
  :price (:groups ("timeline") :fallback nil))
(defvkwait "vkWaitSemaphores"
  :kind :wait :operands ((semaphore :timeline) (value :u64) (timeout :u64)) :takes done :on :fence
  :requires timeline-semaphore
  :price (:groups ("value reached" "submit+wait round trip") :fallback nil))
;; the copy of the frame into the image, on the shared queue: its fence the event that the command buffer is free
(defvkwait "vkQueueSubmit"
  :kind :issue :operands ((queue :queue) (cb :slot)) :reads (cb) :writes (queue image) :gives done
  :price (:groups ("one copy, 256 x 240" "fill64" "empty") :fallback (lavapipe "one copy, 256 x 240")) :p99 1307)
;; FIFO: the presentation engine's queue may make it wait (:on :queue); MAILBOX never waits and a frame may replace
;; the one queued; the image is the engine's until it is acquired again
(defvkwait "vkQueuePresentKHR"
  :kind :issue :operands ((queue :queue) (image :slot) (present-id :u64)) :reads (image) :writes (queue swapchain)
  :gives shown :holds (image :until acquired)
  :on-mode ((:fifo :may-wait :queue) (:mailbox :never-waits t))
  :price (:groups ("FIFO, X11 software WSI") :fallback (lavapipe "FIFO, X11 software WSI")) :p99 67905301)   ; lavapipe: the WSI's copy, and FIFO's block
;; VK_KHR_present_wait: the present id's vblank. Declared: lavapipe (the device measured) has neither present_id nor
;; present_wait, so its :after is not measured; present.c's stamp thread waits for it where a device has it
(defvkwait "vkWaitForPresentKHR" :kind :wait :takes shown :on :vblank)
