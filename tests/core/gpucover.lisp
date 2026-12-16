;;;; gpucover.lisp - cost-model CPU vs GPU cover-batch crossover tests (src/core/gpuslot.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(setq *cost-cpu* 'isa.x86::znver5
      *gpu-slots* nil)
(register-gpu-slot 0 '(:host :sw :cost :cpu :cores 16 :clock-mhz 5000))
(register-gpu-slot 1 '(:host :vk :cost navi44 :device "0000:03:00.0"))
(register-gpu-slot 2 '(:host :vk :cost raphael :device "0000:11:00.0"))

;; 1. Small batch (16 candidates, no :measured-rt-fs):
;;    - slot 1 (navi44, unmeasured launch) is skipped fail-safe (per=0)
;;    - slot 2 (raphael, ~21.6 us measured launch) loses to slot 0 (:sw CPU)
(multiple-value-bind (slot-small end-small notes launch per) (gpu-cover-pick-slot 16 64)
  (assert (= slot-small 0))
  (assert (> end-small 0))
  (assert (= (aref launch 0) 0))
  (assert (= (aref per 1) 0))
  (assert (> (aref launch 2) 0))
  (assert (> (aref per 2) 0))
  (assert (some (lambda (n) (search "unmeasured GPU launch" n)) notes))
  ;; 2. With profiled CPU per-cand = 500 ns (500000000 fs):
  ;;    - n=16 (8 us CPU vs >= 21.6 us raphael) stays on CPU (slot 0)
  ;;    - n=4096 (2048 us CPU vs raphael) crosses over to measured GPU (slot 2)
  (multiple-value-bind (slot-p16 end-p16) (gpu-cover-pick-slot 16 64 :cpu-per-fs 500000000)
    (assert (= slot-p16 0))
    (assert (= end-p16 (* 16 500000000)))
    (multiple-value-bind (slot-p4k end-p4k) (gpu-cover-pick-slot 4096 64 :cpu-per-fs 500000000)
      (assert (= slot-p4k 2))
      (assert (< end-p4k (* 4096 500000000)))
      ;; 3. Runtime-calibrated dGPU (navi44 = 60 us) vs committed iGPU (raphael = ~21.6 us) & CPU:
      ;;    - n=16 -> CPU (slot 0) beats ~21.6 us launch
      ;;    - n=4096 -> iGPU (slot 2) beats CPU and dGPU's 60 us launch
      ;;    - n=250000 -> dGPU (slot 1) throughput overtakes iGPU (~79 us) & CPU
      (let ((rt '((1 . 60000000000))))
        (multiple-value-bind (slot-rt16 end-rt16)
            (gpu-cover-pick-slot 16 64 :cpu-per-fs 500000000 :measured-rt-fs rt)
          (multiple-value-bind (slot-rt4k end-rt4k)
              (gpu-cover-pick-slot 4096 64 :cpu-per-fs 500000000 :measured-rt-fs rt)
            (multiple-value-bind (slot-rt250k end-rt250k)
                (gpu-cover-pick-slot 250000 64 :cpu-per-fs 500000000 :measured-rt-fs rt)
              (assert (= slot-rt16 0))
              (assert (<= end-rt16 (* 16 500000000)))
              (assert (= slot-rt4k 2))
              (assert (< end-rt4k (* 4096 500000000)))
              (assert (= slot-rt250k 1))
              (assert (< end-rt250k (* 250000 500000000)))
              (format t "cover-pick-ok: small=~D p16=~D p4096=~D rt16=~D rt4096=~D rt250k=~D~%"
                      slot-small slot-p16 slot-p4k slot-rt16 slot-rt4k slot-rt250k))))))))
