;;;; vkcost.lisp - the Vulkan command prices of the rtx4090 model (DEFVKCOST, from tools/vkcost).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.spirv)

(defun vkcost-show (what ns)
  "WHAT and NS rounded to a tenth of a ns, or - for no price"
  (format t "~a: ~a~%" what (if ns (/ (round (* 10 ns)) 10.0) "-")))

(let ((m (find-cost-model 'rtx4090)))
  (format t "rtx4090: ~a command fits, ~a groups of vkCmdDraw~%"
          (length (costm-commands m)) (length (cost-command-groups m "vkCmdDraw")))
  ;; a draw: 3 vertices into one pixel, 1M vertices over half the 1024x1024 target;
  ;; one pipeline's, and the median over the pipelines when it is not known
  (dolist (c '((:vertices 3 :pixels 0) (:vertices 1048575 :pixels 524288)))
    (vkcost-show (format nil "vkCmdDraw ~a gpu, trivial" c)
                 (cost-command-price m "vkCmdDraw" :group "trivial, blend off, depth off" :counts c))
    (vkcost-show (format nil "vkCmdDraw ~a gpu, heavy" c)
                 (cost-command-price m "vkCmdDraw" :group "heavy, blend off, depth off" :counts c))
    (vkcost-show (format nil "vkCmdDraw ~a gpu, median" c) (cost-command-price m "vkCmdDraw" :counts c))
    (vkcost-show (format nil "vkCmdDraw ~a cpu, median" c)
                 (cost-command-price m "vkCmdDraw" :counts c :metric :cpu)))
  (vkcost-show "vkCmdCopyBuffer 64 MiB device-local gpu"
               (cost-command-price m "vkCmdCopyBuffer" :group "src device-local" :counts '(:bytes 67108864)))
  (vkcost-show "vkCmdDispatch 1024 groups trivial gpu"
               (cost-command-price m "vkCmdDispatch" :group "trivial" :counts '(:groups-of-64 1024)))
  (vkcost-show "vkQueueSubmit 8 command buffers cpu"
               (cost-command-price m "vkQueueSubmit" :group "empty" :counts '(:command-buffers 8) :metric :cpu))
  (vkcost-show "vkQueueSubmit 8 command buffers gpu (none measured)"
               (cost-command-price m "vkQueueSubmit" :group "empty" :counts '(:command-buffers 8)))
  (vkcost-show "an unknown command" (cost-command-price m "vkCmdNothing"))
  (vkcost-show "an unknown group" (cost-command-price m "vkCmdDraw" :group "no such pipeline"))
  ;; every fit: a term per category, A first, and numbers in each
  (dolist (e (costm-commands m))
    (dolist (fit (cdr e))
      (when fit
        (unless (and (eq (first (first (getf fit :terms))) :a)
                     (every (lambda (term) (and (keywordp (first term)) (numberp (second term))
                                                (or (null (third term)) (numberp (third term)))))
                            (getf fit :terms))
                     (integerp (getf fit :points)) (numberp (getf fit :resid)))
          (format t "bad fit: ~s~%" e)))))
  ;; the models without measured commands have none
  (format t "ga104: ~a command fits~%" (length (costm-commands (find-cost-model 'ga104)))))
