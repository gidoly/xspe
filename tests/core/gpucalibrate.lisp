;;;; gpucalibrate.lisp - calibration micro-benchmarks & dynamic gpuslot pricing tests (Phase 1.5).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

;; 1. Uncalibrated :dynamic slots still defer to runtime (preserving core_gpuslot contract)
(setq *gpu-slots* nil)
(register-gpu-slot 0 '(:host :sw :cost :cpu :dynamic t))
(register-gpu-slot 1 '(:host :vk :cost generic-gpu :dynamic t))
(multiple-value-bind (l0 p0 why0) (gpu-slot-price 0 '(:item ((:alu . 24))))
  (declare (ignore why0))
  (assert (null l0))
  (assert (search "dynamic, priced at run time" p0)))

;; 2. Discovered slots ranked by measured :cost-fs via gpu-discovered-with-probes
(let* ((disc (list
              (list :index 0 :host :vk :vendor #x1002 :device #x13c0 :tier :native :shadowed nil
                    :discrete nil :uma t :compute-queues 4 :int64 t :ban-srem nil :name "Mock iGPU")
              (list :index 1 :host :vk :vendor #x10de :device #x2684 :tier :native :shadowed nil
                    :discrete t :uma nil :compute-queues 8 :int64 t :ban-srem nil :name "Mock dGPU")))
       (gprobes (list
                 (list :index 0 :ok t :timestamp t :launch-fs 22000000000 :wg-fs 500000000
                       :op-fs 50000 :copy-mbps 0 :cost-fs 54000000000)
                 (list :index 1 :ok t :timestamp t :launch-fs 60000000000 :wg-fs 80000000
                       :op-fs 5000 :copy-mbps 24000 :cost-fs 65120000000)))
       (cprobe (list :ok t :op-fs 2000000 :item-fs 500000000))
       (with-p (gpu-discovered-with-probes disc gprobes))
       (sel (gpu-select-discovered with-p)))
  (assert (= (length sel) 2))
  (assert (= (getf (first sel) :index) 0))
  (assert (= (getf (second sel) :index) 1))

  ;; 3. Calibrate :dynamic slots from CPU + GPU probes (CPU -> iGPU -> dGPU crossover, zero hardcoded thresholds)
  (setq *gpu-slots* nil)
  (multiple-value-bind (slots probes rt cp)
      (gpu-calibrate-slots :cpu-probe cprobe :gpu-probes gprobes :discovered disc :register t)
    (declare (ignore probes cp))
    (assert (= (length slots) 3))
    (assert (= (length rt) 2))
    (multiple-value-bind (sl0 sp0) (gpu-slot-price 0 '(:item ((:alu . 24) (:load . 10))))
      (multiple-value-bind (sl1 sp1) (gpu-slot-price 1 '(:item ((:alu . 24) (:load . 10)) :bytes 64))
        (multiple-value-bind (sl2 sp2) (gpu-slot-price 2 '(:item ((:alu . 24) (:load . 10)) :bytes 64))
          (assert (= sl0 0))
          (assert (> sp0 0))
          (assert (= sl1 22000000000))
          (assert (> sp1 0))
          (assert (= sl2 60000000000))
          (assert (> sp2 0))
          (assert (< sp2 sp1))))))

  ;; Verify crossover via gpu-calibrate-cover-pick: n=16 -> CPU(0), n=4096 -> iGPU(1), n=250000 -> dGPU(2)
  (multiple-value-bind (s16 e16) (gpu-calibrate-cover-pick 16 64 :cpu-probe cprobe :gpu-probes gprobes :discovered disc)
    (multiple-value-bind (s4k e4k) (gpu-calibrate-cover-pick 4096 64 :cpu-probe cprobe :gpu-probes gprobes :discovered disc)
      (multiple-value-bind (s250k e250k) (gpu-calibrate-cover-pick 250000 64 :cpu-probe cprobe :gpu-probes gprobes :discovered disc)
        (assert (= s16 0))
        (assert (= e16 (* 16 500000000)))
        (assert (= s4k 1))
        (assert (< e4k (* 4096 500000000)))
        (assert (= s250k 2))
        (assert (< e250k (* 250000 500000000)))

        ;; 4. Headless / nogpu fallback when no GPU devices are discovered
        (setq *gpu-slots* nil)
        (multiple-value-bind (snogpu enogpu)
            (gpu-calibrate-cover-pick 4096 64 :cpu-probe cprobe :gpu-probes nil :discovered nil)
          (assert (= snogpu 0))
          (assert (= enogpu (* 4096 500000000)))
          (format t "calibrate-ok: order=~D,~D pick=~D,~D,~D nogpu=~D~%"
                  (getf (first sel) :index) (getf (second sel) :index) s16 s4k s250k snogpu))))))

;; 5. Live %cpu-probe and %gpu-probe structural invariants (degrades cleanly on nogpu/headless)
(when (fboundp '%cpu-probe)
  (let ((cp (funcall '%cpu-probe)))
    (assert (listp cp))
    (when (getf cp :ok)
      (assert (> (getf cp :op-fs) 0))
      (assert (> (getf cp :item-fs) 0)))))

(when (fboundp '%gpu-probe)
  (let ((gp (funcall '%gpu-probe)))
    (assert (listp gp))
    (dolist (p gp)
      (assert (integerp (getf p :index)))
      (when (getf p :ok)
        (assert (>= (getf p :launch-fs) 0))
        (assert (> (getf p :wg-fs) 0))
        (assert (> (getf p :op-fs) 0))
        (assert (> (getf p :cost-fs) 0))))))
(format t "calibrate-live-ok: t~%")
