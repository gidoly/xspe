;;;; vkcost.lisp - the Vulkan command prices of the ad102, ga104, gp107, raven, navi22 and navi32 models (DEFVKCOST, from tools/vkcost).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.spirv)

(defun vkcost-show (what ns)
  "WHAT and NS rounded to a tenth of a ns, or - for no price"
  (format t "~a: ~a~%" what (if ns (/ (round (* 10 ns)) 10.0) "-")))

(let ((m (find-cost-model 'ad102)))
  (format t "ad102: ~a command fits, ~a groups of vkCmdDraw~%"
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
          (format t "bad fit: ~s~%" e))))))

;; ga104: its own shader rows (ucas) and its own command prices (tools/vkcost)
(let ((m (find-cost-model 'ga104)))
  (format t "ga104: ~a command fits, ~a groups of vkCmdDraw~%"
          (length (costm-commands m)) (length (cost-command-groups m "vkCmdDraw")))
  (vkcost-show "ga104 vkCmdDraw (:vertices 3 :pixels 0) gpu, trivial"
               (cost-command-price m "vkCmdDraw" :group "trivial, blend off, depth off"
                                   :counts '(:vertices 3 :pixels 0)))
  (vkcost-show "ga104 vkCmdCopyBuffer 64 MiB device-local gpu"
               (cost-command-price m "vkCmdCopyBuffer" :group "src device-local" :counts '(:bytes 67108864)))
  (vkcost-show "ga104 vkCmdDispatch 1024 groups trivial gpu"
               (cost-command-price m "vkCmdDispatch" :group "trivial" :counts '(:groups-of-64 1024)))
  (vkcost-show "ga104 vkQueueSubmit 8 command buffers cpu"
               (cost-command-price m "vkQueueSubmit" :group "empty" :counts '(:command-buffers 8) :metric :cpu))
  ;; every fit: a term per category, A first, and numbers in each
  (dolist (e (costm-commands m))
    (dolist (fit (cdr e))
      (when fit
        (unless (and (eq (first (first (getf fit :terms))) :a)
                     (every (lambda (term) (and (keywordp (first term)) (numberp (second term))
                                                (or (null (third term)) (numberp (third term)))))
                            (getf fit :terms))
                     (integerp (getf fit :points)) (numberp (getf fit :resid)))
          (format t "bad fit: ~s~%" e))))))

;; navi22: its own command prices; its shader rows are vangogh's
(let ((m (find-cost-model 'navi22)) (v (find-cost-model 'vangogh)))
  (format t "navi22: ~a command fits, ~a groups of vkCmdDraw~%"
          (length (costm-commands m)) (length (cost-command-groups m "vkCmdDraw")))
  (vkcost-show "navi22 vkQueueSubmit 1 command buffer cpu"
               (cost-command-price m "vkQueueSubmit" :group "empty" :counts '(:command-buffers 1) :metric :cpu))
  (vkcost-show "navi22 vkQueueSubmit 64 command buffers cpu"
               (cost-command-price m "vkQueueSubmit" :group "empty" :counts '(:command-buffers 64) :metric :cpu))
  (vkcost-show "navi22 vkCmdCopyBuffer 4 MiB host-visible gpu"
               (cost-command-price m "vkCmdCopyBuffer" :group "src host-visible" :counts '(:bytes 4194304)))
  (vkcost-show "navi22 vkCmdDispatch 1024 groups trivial gpu"
               (cost-command-price m "vkCmdDispatch" :group "trivial" :counts '(:groups-of-64 1024)))
  (format t "navi22's shader rows are vangogh's: ~a~%"
          (every (lambda (class)
                   (let ((a (cost-class-entry m class)) (b (cost-class-entry v class)))
                     (and a b (equal (cost-lat a) (cost-lat b)) (equal (cost-rtp a) (cost-rtp b))
                          (eq (cost-src a) (cost-src b)))))
                 (union (cost-model-classes m) (cost-model-classes v))))
  (format t "vangogh: ~a command fits~%" (length (costm-commands v))))

;; navi31: its own command prices; its shader rows are phoenix's
(let ((m (find-cost-model 'navi31)) (p (find-cost-model 'phoenix)))
  (format t "navi31: ~a command fits, ~a groups of vkCmdDraw~%"
          (length (costm-commands m)) (length (cost-command-groups m "vkCmdDraw")))
  (vkcost-show "navi31 vkQueueSubmit 1 command buffer cpu"
               (cost-command-price m "vkQueueSubmit" :group "empty" :counts '(:command-buffers 1) :metric :cpu))
  (vkcost-show "navi31 vkQueueSubmit 64 command buffers cpu"
               (cost-command-price m "vkQueueSubmit" :group "empty" :counts '(:command-buffers 64) :metric :cpu))
  (vkcost-show "navi31 vkCmdCopyBuffer 4 MiB host-visible gpu"
               (cost-command-price m "vkCmdCopyBuffer" :group "src host-visible" :counts '(:bytes 4194304)))
  (vkcost-show "navi31 vkCmdDispatch 1024 groups trivial gpu"
               (cost-command-price m "vkCmdDispatch" :group "trivial" :counts '(:groups-of-64 1024)))
  (format t "navi31's shader rows are phoenix's: ~a~%"
          (every (lambda (class)
                   (let ((a (cost-class-entry m class)) (b (cost-class-entry p class)))
                     (and a b (equal (cost-lat a) (cost-lat b)) (equal (cost-rtp a) (cost-rtp b))
                          (eq (cost-src a) (cost-src b)))))
                 (union (cost-model-classes m) (cost-model-classes p)))))

;; navi32: its own command prices; its shader rows are phoenix's
(let ((m (find-cost-model 'navi32)) (p (find-cost-model 'phoenix)))
  (format t "navi32: ~a command fits, ~a groups of vkCmdDraw~%"
          (length (costm-commands m)) (length (cost-command-groups m "vkCmdDraw")))
  (vkcost-show "navi32 vkQueueSubmit 1 command buffer cpu"
               (cost-command-price m "vkQueueSubmit" :group "empty" :counts '(:command-buffers 1) :metric :cpu))
  (vkcost-show "navi32 vkQueueSubmit 64 command buffers cpu"
               (cost-command-price m "vkQueueSubmit" :group "empty" :counts '(:command-buffers 64) :metric :cpu))
  (vkcost-show "navi32 vkCmdCopyBuffer 4 MiB host-visible gpu"
               (cost-command-price m "vkCmdCopyBuffer" :group "src host-visible" :counts '(:bytes 4194304)))
  (vkcost-show "navi32 vkCmdDispatch 1024 groups trivial gpu"
               (cost-command-price m "vkCmdDispatch" :group "trivial" :counts '(:groups-of-64 1024)))
  (format t "navi32's shader rows are phoenix's: ~a~%"
          (every (lambda (class)
                   (let ((a (cost-class-entry m class)) (b (cost-class-entry p class)))
                     (and a b (equal (cost-lat a) (cost-lat b)) (equal (cost-rtp a) (cost-rtp b))
                          (eq (cost-src a) (cost-src b)))))
                 (union (cost-model-classes m) (cost-model-classes p))))
  (format t "phoenix: ~a command fits~%" (length (costm-commands p))))

;; raven: its own shader rows (ucas) and its own command prices (tools/vkcost)
(let ((m (find-cost-model 'raven)))
  (format t "raven: ~a command fits, ~a groups of vkCmdDraw~%"
          (length (costm-commands m)) (length (cost-command-groups m "vkCmdDraw")))
  (vkcost-show "raven vkCmdDraw (:vertices 3 :pixels 0) gpu, trivial"
               (cost-command-price m "vkCmdDraw" :group "trivial, blend off, depth off"
                                   :counts '(:vertices 3 :pixels 0)))
  (vkcost-show "raven vkCmdCopyBuffer 64 MiB device-local gpu"
               (cost-command-price m "vkCmdCopyBuffer" :group "src device-local" :counts '(:bytes 67108864)))
  (vkcost-show "raven vkCmdCopyBuffer 4 MiB host-visible gpu"
               (cost-command-price m "vkCmdCopyBuffer" :group "src host-visible" :counts '(:bytes 4194304)))
  (vkcost-show "raven vkCmdDispatch 1024 groups trivial gpu"
               (cost-command-price m "vkCmdDispatch" :group "trivial" :counts '(:groups-of-64 1024)))
  (vkcost-show "raven vkQueueSubmit 8 command buffers cpu"
               (cost-command-price m "vkQueueSubmit" :group "empty" :counts '(:command-buffers 8) :metric :cpu))
  ;; every fit: a term per category, A first, and numbers in each
  (dolist (e (costm-commands m))
    (dolist (fit (cdr e))
      (when fit
        (unless (and (eq (first (first (getf fit :terms))) :a)
                     (every (lambda (term) (and (keywordp (first term)) (numberp (second term))
                                                (or (null (third term)) (numberp (third term)))))
                            (getf fit :terms))
                     (integerp (getf fit :points)) (numberp (getf fit :resid)))
          (format t "bad fit: ~s~%" e))))))

;; gp107: its own shader rows (ucas) and its own command prices (tools/vkcost)
(let ((m (find-cost-model 'gp107)))
  (format t "gp107: ~a command fits, ~a groups of vkCmdDraw~%"
          (length (costm-commands m)) (length (cost-command-groups m "vkCmdDraw")))
  (vkcost-show "gp107 vkCmdDraw (:vertices 3 :pixels 0) gpu, trivial"
               (cost-command-price m "vkCmdDraw" :group "trivial, blend off, depth off"
                                   :counts '(:vertices 3 :pixels 0)))
  (vkcost-show "gp107 vkCmdCopyBuffer 64 MiB device-local gpu"
               (cost-command-price m "vkCmdCopyBuffer" :group "src device-local" :counts '(:bytes 67108864)))
  (vkcost-show "gp107 vkCmdCopyBuffer 4 MiB host-visible gpu"
               (cost-command-price m "vkCmdCopyBuffer" :group "src host-visible" :counts '(:bytes 4194304)))
  (vkcost-show "gp107 vkCmdDispatch 1024 groups trivial gpu"
               (cost-command-price m "vkCmdDispatch" :group "trivial" :counts '(:groups-of-64 1024)))
  (vkcost-show "gp107 vkQueueSubmit 8 command buffers cpu"
               (cost-command-price m "vkQueueSubmit" :group "empty" :counts '(:command-buffers 8) :metric :cpu))
  ;; every fit: a term per category, A first, and numbers in each
  (dolist (e (costm-commands m))
    (dolist (fit (cdr e))
      (when fit
        (unless (and (eq (first (first (getf fit :terms))) :a)
                     (every (lambda (term) (and (keywordp (first term)) (numberp (second term))
                                                (or (null (third term)) (numberp (third term)))))
                            (getf fit :terms))
                     (integerp (getf fit :points)) (numberp (getf fit :resid)))
          (format t "bad fit: ~s~%" e))))))
