;;;; gpudiscover.lisp - tests for runtime GPU slot metadata & cost-model tier selection (Phase 1.5 PR 1G).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; Deterministic 5-device stand-in covering wrapper shadowing, raw vs native, software, and UMA
(let* ((mock (list
              (list :index 0 :host :vk :vendor #x10de :device #x2684 :tier :wrapper :shadowed t
                    :discrete t :uma nil :compute-queues 2 :int64 t :ban-srem nil :name "Wrapper dGPU")
              (list :index 1 :host :vk :vendor #x10de :device #x2684 :tier :native :shadowed nil
                    :discrete t :uma nil :compute-queues 8 :int64 t :ban-srem t :name "Native dGPU")
              (list :index 2 :host :vk :vendor #x1002 :device #x13c0 :tier :wrapper :shadowed t
                    :discrete nil :uma t :compute-queues 1 :int64 t :ban-srem nil :name "Wrapper iGPU")
              (list :index 3 :host :vk :vendor #x1002 :device #x13c0 :tier :native :shadowed nil
                    :discrete nil :uma t :compute-queues 4 :int64 t :ban-srem nil :name "Native iGPU")
              (list :index 4 :host :vk :vendor #x10005 :device 0 :tier :software :shadowed nil
                    :discrete nil :uma nil :compute-queues 1 :int64 nil :ban-srem nil :name "llvmpipe")))
       (picked (gpu-select-discovered mock)))
  (format t "tiers: raw=~D native=~D wrapper=~D sw=~D~%"
          (gpu-tier-rank :raw) (gpu-tier-rank :native) (gpu-tier-rank :wrapper) (gpu-tier-rank :software))
  (format t "selected indices:~{ ~D~}~%" (mapcar (lambda (s) (getf s :index)) picked))
  (dolist (s picked)
    (let ((sp (gpu-discovered-slot->spec s)))
      (format t "  slot ~D: host=~S mem=~S tier=~S queues=~D ban-srem=~S~%"
              (getf s :index) (getf sp :host) (getf sp :memory) (getf sp :tier)
              (getf sp :compute-queues) (getf sp :ban-srem))))
  ;; Fallback when only wrappers/software exist picks best wrapper over software
  (let* ((only-wrap (list (fifth mock) (first mock)))
         (fb (gpu-select-discovered only-wrap)))
    (format t "wrapper-only fallback:~{ ~D~}~%" (mapcar (lambda (s) (getf s :index)) fb)))
  ;; Measured cost beats unprobed tier tie-break even on a shadowed wrapper
  (let* ((probed (list
                  (list :index 0 :tier :wrapper :shadowed t :cost-fs 500000)
                  (list :index 1 :tier :native :shadowed nil :cost-fs 900000)))
         (by-cost (gpu-select-discovered probed)))
    (format t "cost-first order:~{ ~D~}~%" (mapcar (lambda (s) (getf s :index)) by-cost)))
  ;; Live runtime primitive structural invariant (counts differ per host, never printed raw)
  (when (fboundp '%gpu-slots)
    (let ((live (%gpu-slots)))
      (assert (listp live))
      (dolist (s live)
        (assert (keywordp (getf s :tier)))
        (assert (integerp (getf s :vendor)))
        (assert (stringp (getf s :name)))
        (let ((sp (gpu-discovered-slot->spec s)))
          (assert (member (getf sp :memory) '(:shared :local)))))))
  (format t "discover-invariants-ok: t~%"))
