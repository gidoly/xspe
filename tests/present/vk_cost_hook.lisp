;;;; vk_cost_hook.lisp - verify present/frame.lisp + vkgfx.lisp calibrated pass-host & *vk-cost-hook* wiring.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(setq *print-pretty* nil)

;; frame.lisp was loaded with *cost-gpu* = ad102 (measured DEFVKCOST fits)
(assert (eq core:*cost-gpu* 'isa.spirv::ad102))
(assert (eq *present-vk-pass-host* :vk-calibrated))
(assert (= +vkp-defer-clear+ 1))
(assert (= +vkp-barrier-color+ 1))
(assert (= +vkp-barrier-depth+ 2))
(assert (= +vkp-barrier-color-depth+ 3))

;; present-read-restarts uses calibrated *vk-cost-hook* around vk-state-change-plan
(assert (= (present-read-restarts) 1))

;; present-vkgfx-lower-writes expands cleanly with calibrated *vk-cost-hook*
(let ((exp (macroexpand-1 '(present-vkgfx-lower-writes '((viewport x) (depth test)) a cb g pso))))
  (assert (and (consp exp) (eq (car exp) 'progn))))

(format t "present-vk-cost-hook: ok host=~(~A~) defer=~D barriers=~D/~D/~D~%"
        *present-vk-pass-host* +vkp-defer-clear+
        +vkp-barrier-color+ +vkp-barrier-depth+ +vkp-barrier-color-depth+)
