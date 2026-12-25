;;;; vk_wait_timeline.lisp - parameterized Vulkan wait pricing and timeline semaphore selection tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(defun assert-near (actual expected tol label)
  (unless (and (numberp actual) (<= (abs (- actual expected)) tol))
    (error "FAIL ~A: got ~S, expected ~S (+/- ~S)" label actual expected tol)))

(defun assert-eq-val (actual expected label)
  (unless (equal actual expected)
    (error "FAIL ~A: got ~S, expected ~S" label actual expected)))

;; 1. ad102 with timelineSemaphore available: vkGetSemaphoreCounterValue (23.4 ns) beats
;;    vkGetFenceStatus (210.6 ns), so the solver automatically picks timeline polling.
(let ((*cost-gpu* 'ad102)
      (*driver-bans* nil))
  (let ((tl-poll (isa.vk:vk-wait-cpu-ns "vkGetSemaphoreCounterValue"))
        (fn-poll (isa.vk:vk-wait-cpu-ns "vkGetFenceStatus"))
        (tl-wait (isa.vk:vk-wait-cpu-ns "vkWaitSemaphores"))
        (fn-wait (isa.vk:vk-wait-cpu-ns "vkWaitForFences")))
    (assert-near tl-poll 23.4 0.5 "ad102 vkGetSemaphoreCounterValue ns")
    (assert-near fn-poll 210.6 0.5 "ad102 vkGetFenceStatus ns")
    (unless (< tl-poll fn-poll)
      (error "FAIL ad102 poll ordering: ~S not < ~S" tl-poll fn-poll))
    (assert-near tl-wait 3352.5 1.0 "ad102 vkWaitSemaphores ns")
    (assert-near fn-wait 220.2 0.5 "ad102 vkWaitForFences ns"))
  ;; Unmeasured swapchain command on ad102 falls back cleanly to lavapipe
  (multiple-value-bind (m g ns) (isa.vk:vk-wait-price-resolve "vkAcquireNextImageKHR")
    (declare (ignore g))
    (assert-eq-val (string-upcase (symbol-name m)) "LAVAPIPE" "ad102 fallback model for vkAcquireNextImageKHR")
    (assert-near ns 1812 1.0 "ad102 fallback ns for vkAcquireNextImageKHR"))
  ;; Refresh vulkan hostisa and verify hostcmd-cpu + hostisa-choose + scanout poll command
  (vk-hostisa-refresh 'ad102 '(:timeline-semaphore))
  (assert-eq-val (hostcmd-cpu 'vulkan "vkGetSemaphoreCounterValue") 23 "ad102 hostcmd-cpu timeline poll")
  (assert-eq-val (hostcmd-cpu 'vulkan "vkGetFenceStatus") 210 "ad102 hostcmd-cpu fence poll")
  (let ((chosen (hostisa-choose 'vulkan '(:timeline-semaphore)))
        (dyn (hostisa-choose 'vulkan :dynamic)))
    (assert-eq-val (cdr (assoc 'poll chosen)) '(timeline) "ad102 poll choice with timelineSemaphore")
    (assert-eq-val (cdr (assoc 'wait chosen)) '(fence) "ad102 wait choice (fence faster than timeline wait)")
    (assert-eq-val (cdr (assoc 'poll dyn)) '(timeline fence) "ad102 dynamic poll order")
    (assert-eq-val (cdr (assoc 'wait dyn)) '(fence timeline) "ad102 dynamic wait order"))
  (assert-eq-val (vk-hostisa-poll-command 'ad102 '(:timeline-semaphore)) "vkGetSemaphoreCounterValue"
                 "ad102 selected poll command")
  (assert-eq-val (vk-hostisa-wait-command 'ad102 '(:timeline-semaphore)) "vkWaitForFences"
                 "ad102 selected wait command")
  (unless (member "vkGetSemaphoreCounterValue" (getf (hostisa-prop 'vulkan :scanout) :issue) :test #'string=)
    (error "FAIL ad102 scanout issue did not select vkGetSemaphoreCounterValue: ~S"
           (getf (hostisa-prop 'vulkan :scanout) :issue))))

;; 2. ad102 when timelineSemaphore is unavailable (facts nil): falls back cleanly to fences
(let ((*cost-gpu* 'ad102)
      (*driver-bans* nil))
  (assert-eq-val (vk-hostisa-poll-command 'ad102 nil) "vkGetFenceStatus"
                 "ad102 poll fallback when timelineSemaphore unavailable")
  (assert-eq-val (cdr (assoc 'poll (hostisa-choose 'vulkan nil))) '(fence)
                 "ad102 hostisa-choose poll floor when facts nil"))

;; 3. ad102 when timelineSemaphore is driver-banned: falls back cleanly to fences even when facts include it
(let ((*cost-gpu* 'ad102)
      (*driver-bans* '((99 :off :feature "timelineSemaphore" "test timeline ban"))))
  (assert-eq-val (isa.vk:vk-timeline-semaphore-available-p '(:timeline-semaphore)) nil
                 "driver-banned timelineSemaphore unavailable")
  (assert-eq-val (isa.vk:vk-wait-available-p "vkGetSemaphoreCounterValue" '(:timeline-semaphore)) nil
                 "driver-banned vkGetSemaphoreCounterValue unavailable")
  (assert-eq-val (isa.vk:vk-wait-available-p "vkWaitSemaphores" '(:timeline-semaphore)) nil
                 "driver-banned vkWaitSemaphores unavailable")
  (assert-eq-val (isa.vk:vk-wait-available-p "vkGetFenceStatus" '(:timeline-semaphore)) t
                 "vkGetFenceStatus remains available when timelineSemaphore banned")
  (assert-eq-val (vk-hostisa-poll-command 'ad102 '(:timeline-semaphore)) "vkGetFenceStatus"
                 "ad102 poll fallback when timelineSemaphore banned")
  (assert-eq-val (cdr (assoc 'poll (hostisa-choose 'vulkan '(:timeline-semaphore)))) '(fence)
                 "ad102 hostisa-choose poll fallback when timelineSemaphore banned"))

;; 4. lavapipe: no timeline semaphore fit -> falls back cleanly to fences
(let ((*cost-gpu* 'lavapipe)
      (*driver-bans* nil))
  (assert-eq-val (isa.vk:vk-wait-cpu-ns "vkGetSemaphoreCounterValue") nil
                 "lavapipe vkGetSemaphoreCounterValue unmeasured")
  (assert-near (isa.vk:vk-wait-cpu-ns "vkGetFenceStatus") 221 1.0
               "lavapipe vkGetFenceStatus ns")
  (assert-eq-val (vk-hostisa-poll-command 'lavapipe '(:timeline-semaphore)) "vkGetFenceStatus"
                 "lavapipe poll falls back to fence")
  (assert-eq-val (cdr (assoc 'poll (hostisa-choose 'vulkan '(:timeline-semaphore)))) '(fence)
                 "lavapipe hostisa-choose poll falls back to fence"))

;; 5. generic-gpu and nil: fallback to lavapipe for fence poll, no timeline fit -> fences
(dolist (m '(generic-gpu nil))
  (let ((*cost-gpu* m)
        (*driver-bans* nil))
    (assert-eq-val (isa.vk:vk-wait-cpu-ns "vkGetSemaphoreCounterValue") nil
                   (format nil "~A vkGetSemaphoreCounterValue unmeasured" m))
    (assert-near (isa.vk:vk-wait-cpu-ns "vkGetFenceStatus") 221 1.0
                 (format nil "~A vkGetFenceStatus fallback to lavapipe" m))
    (assert-eq-val (vk-hostisa-poll-command m '(:timeline-semaphore)) "vkGetFenceStatus"
                   (format nil "~A poll falls back to fence" m))
    (assert-eq-val (cdr (assoc 'poll (hostisa-choose 'vulkan '(:timeline-semaphore)))) '(fence)
                   (format nil "~A hostisa-choose poll falls back to fence" m))))

(host-write-string "PASS: vk_wait_timeline")
(host-newline)
