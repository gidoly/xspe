;;;; vk.lisp - the Vulkan present (XSPE_GPU=vk, tools/ctil/resolute/vulkan/present.c) as the frame's command ISA: src/isa/vk's commands, read through the hook.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; docs/hostisa.md. Vulkan is an ISA of src/isa (src/isa/vk: its commands generated from vk.xml, their costs,
;;;; their meanings); its calls' waits are src/isa/vk/wait.lisp's DEFAPICALLs and their CPU lavapipe's measured
;;;; fits (src/isa/spirv/cost/mesa/lavapipe.lisp). Here only what the frame needs on top: the present path's
;;;; resources and event sources, and its scanout (the calls the frame's end makes, in order).
;;;;
;;;; With the table (the way :mux), the frame's end shows on the machine's thread: vkAcquireNextImageKHR with timeout
;;;; 0 and a fence, the fence polled (an image not free yet retried at the deadline wait's wakes), the copy
;;;; submitted, vkQueuePresentKHR with a present id. vkWaitForPresentKHR on a stamp thread that only reads the clock
;;;; gives the vblank's stamp. With the way :helper, or the table off, present.c's display thread.
;;;;
;;;; The stamps need the device's VK_KHR_present_id and VK_KHR_present_wait (the source's :needs): a build whose facts
;;;; (gen/vklimits.lisp) lack them, lavapipe's or a spec build's, has no vblank anchor and paces, its kit's header
;;;; saying so (src/isel/hostisa.lisp, HOSTISA-SCANOUT-HELD). A dynamic build keeps the anchor: the run's device decides.
;;;;
;;;; The two paths to the swapchain's image (docs/window.md, "Present paths") are priced as frames of their own
;;;; (:paths, HOSTISA-PATH-CHOOSE) for a run whose present mode lets either be taken (MAILBOX, IMMEDIATE; FIFO is
;;;; always copied: its acquire waits for a vblank, which only the show may do): copied, the frame blits into SHOW and
;;;; the show acquires, waits for the image's fence, copies and presents; direct, the frame acquires with timeout 0,
;;;; blits into the image in its own commands and presents, a frame with no free image not shown (:degrades). Each
;;;; path's present is priced by its own measure (the cost model's group); the kit's header says the one taken
;;;; (HOSTISA_VULKAN_PATH), which present.c follows.

(in-package :isel)

(defun vk-host-wait-cpu-ns (command &key (model *cost-gpu*) groups (fallback 'lavapipe))
  "Measured CPU ns of Vulkan wait COMMAND under MODEL (*COST-GPU*), falling back to FALLBACK."
  (let* ((pkg (find-package :isa.vk))
         (fn (and pkg (find-symbol "VK-WAIT-CPU-NS" pkg))))
    (if (and fn (fboundp fn))
        (funcall fn command :model model :group groups :fallback fallback)
        (flet ((try (m gs)
                 (let ((cm (and m (find-cost-model m nil))))
                   (when (and cm (costm-commands cm))
                     (dolist (g gs)
                       (let ((ns (cost-command-price m command :group g :metric :cpu)))
                         (when (and (numberp ns) (> ns 0))
                           (return-from try ns))))
                     (let ((ns (cost-command-price m command :metric :cpu)))
                       (and (numberp ns) (> ns 0) ns))))))
          (or (try model groups) (try fallback groups))))))

(defun vk-host-timeline-available-p (&optional (facts :build))
  "Non-nil when timeline semaphores are supported under FACTS and not driver-banned."
  (let* ((pkg (find-package :isa.vk))
         (fn (and pkg (find-symbol "VK-TIMELINE-SEMAPHORE-AVAILABLE-P" pkg))))
    (if (and fn (fboundp fn))
        (funcall fn facts)
        (and (not (driver-banned :feature "timelineSemaphore"))
             (not (driver-banned :extension "VK_KHR_timeline_semaphore"))
             (cond ((eq facts :dynamic) t)
                   ((listp facts)
                    (and (or (member :timeline-semaphore facts :test #'eq)
                             (member "timelineSemaphore" facts :test #'equal)
                             (member "VK_KHR_timeline_semaphore" facts :test #'equal))
                         t))
                   (t nil))))))

(defun vk-host-timeline-beats-fence-p (tl-cmd tl-groups fn-cmd fn-groups &key (model *cost-gpu*) (fn-fallback 'lavapipe))
  "Non-nil when timeline semaphore command TL-CMD is measured strictly faster than fence command FN-CMD
   under MODEL (*COST-GPU*), and timelineSemaphore is not driver-banned."
  (and (not (driver-banned :feature "timelineSemaphore"))
       (not (driver-banned :extension "VK_KHR_timeline_semaphore"))
       (let ((tl-ns (vk-host-wait-cpu-ns tl-cmd :model model :groups tl-groups :fallback nil))
             (fn-ns (vk-host-wait-cpu-ns fn-cmd :model model :groups fn-groups :fallback fn-fallback)))
         (and (numberp tl-ns) (> tl-ns 0)
              (or (null fn-ns) (< tl-ns fn-ns))))))

(defun vk-host-wait-choices (&optional (model *cost-gpu*))
  "Poll and blocking-wait :choices for DEFHOSTISA VULKAN derived from MODEL's DEFVKCOST fits.
   When timeline polling/waiting measures cheaper than fence polling/waiting and is not driver-banned,
   TIMELINE is preferred whenever :timeline-semaphore holds; otherwise FENCE wins unconditionally."
  (let ((poll-tl-wins (vk-host-timeline-beats-fence-p
                       "vkGetSemaphoreCounterValue" '("timeline")
                       "vkGetFenceStatus" '("signaled fence" "signalled")
                       :model model :fn-fallback 'lavapipe))
        (wait-tl-wins (vk-host-timeline-beats-fence-p
                       "vkWaitSemaphores" '("value reached" "submit+wait round trip")
                       "vkWaitForFences" '("signaled fence" "submit+wait round trip")
                       :model model :fn-fallback nil)))
    `((poll ,(if poll-tl-wins
                 '(timeline :needs (:timeline-semaphore))
                 '(timeline :needs (:timeline-semaphore) :degrades 1))
            (fence))
      (wait ,(if wait-tl-wins
                 '(timeline :needs (:timeline-semaphore))
                 '(timeline :needs (:timeline-semaphore) :degrades 1))
            (fence)))))

(defun vk-host-choice-facts (facts)
  "Normalize build/device FACTS for HOSTISA-CHOOSE on VULKAN's wait/poll choices."
  (cond ((eq facts :dynamic) :dynamic)
        ((vk-host-timeline-available-p facts) '(:timeline-semaphore))
        (t nil)))

(defun vk-hostisa-refresh (&optional (model *cost-gpu*) (facts :build))
  "Refresh VULKAN's DEFVKWAIT prices, :choices, and :scanout poll command for MODEL (*COST-GPU*) and FACTS."
  (let* ((pkg (find-package :isa.vk))
         (refresh (and pkg (find-symbol "VK-WAIT-REFRESH-PRICES" pkg))))
    (when (and refresh (fboundp refresh))
      (funcall refresh model)))
  (let* ((choices (vk-host-wait-choices model))
         (entry (assoc 'vulkan *hostisas*))
         (props (copy-list (cdr entry))))
    (when entry
      (setf (getf props :choices) choices)
      (setf (cdr entry) props)
      (let* ((poll-alt (second (assoc 'poll (hostisa-choose 'vulkan (vk-host-choice-facts facts)))))
             (poll-cmd (if (eq poll-alt 'timeline)
                           "vkGetSemaphoreCounterValue"
                           "vkGetFenceStatus"))
             (scanout (copy-list (getf props :scanout))))
        (when scanout
          (setf (getf scanout :issue)
                (list "vkAcquireNextImageKHR" poll-cmd "vkQueueSubmit" "vkQueuePresentKHR"))
          (setf (getf props :scanout) scanout)
          (setf (cdr entry) props)))))
  'vulkan)

(defun vk-hostisa-poll-command (&optional (model *cost-gpu*) (facts :build))
  "Select the cheapest available Vulkan completion-poll command for MODEL and FACTS via HOSTISA-CHOOSE."
  (vk-hostisa-refresh model facts)
  (if (eq (second (assoc 'poll (hostisa-choose 'vulkan (vk-host-choice-facts facts)))) 'timeline)
      "vkGetSemaphoreCounterValue"
      "vkGetFenceStatus"))

(defun vk-hostisa-wait-command (&optional (model *cost-gpu*) (facts :build))
  "Select the cheapest available Vulkan blocking-wait command for MODEL and FACTS via HOSTISA-CHOOSE."
  (vk-hostisa-refresh model facts)
  (if (eq (second (assoc 'wait (hostisa-choose 'vulkan (vk-host-choice-facts facts)))) 'timeline)
      "vkWaitSemaphores"
      "vkWaitForFences"))

(defhostisa vulkan
  :api :vk
  :row ("XSPE_GPU" "vk")
  :clock :monotonic
  :presents t
  :mode :fifo                                   ; the swapchain's property; MAILBOX never waits in the present
  :resources ((queue :queue) (swapchain :surface :modes (:fifo :mailbox :immediate)) (image :slots 3)
              (show :surface) (cb :slots 2))
  :sources ((gpu :kind :fence)
            ;; VK_KHR_present_wait's vblank. Its latch on Xvfb: Mesa's X11 WSI on the server's Present, the fake
            ;; CRTC's 9.7 ms (src/hostisa/window/x11_xcb.lisp); on a display the driver's vblank evasion and the
            ;; WSI's thread: declared, not measured (no display here may be driven)
            (presented :kind :periodic :latch 9700000 :latch-real 700000 :latch-real-verified nil
                       :needs ("VK_KHR_present_id" "VK_KHR_present_wait")))
  :choices ((poll (timeline :needs (:timeline-semaphore) :degrades 1) (fence))
            (wait (timeline :needs (:timeline-semaphore) :degrades 1) (fence)))
  :scanout (:source presented :complete "vkWaitForPresentKHR"
            :issue ("vkAcquireNextImageKHR" "vkGetFenceStatus" "vkQueueSubmit" "vkQueuePresentKHR"))
  :paths ((copied :copies 2 :issue ("vkAcquireNextImageKHR" "vkGetFenceStatus" "vkQueueSubmit" "vkQueuePresentKHR"))
          ;; its present measured on its own (lavapipe: KIT_PRESENT_TIMING's most, 46 ms, the 99th percentile's
          ;; stand-in), the image acquired with no fence to wait for
          (direct :copies 1 :degrades 1
                  :issue ("vkAcquireNextImageKHR" "vkQueueSubmit"
                          ("vkQueuePresentKHR" :group "direct, MAILBOX" :p99 46000000)))))

(vk-hostisa-refresh *cost-gpu* :build)
