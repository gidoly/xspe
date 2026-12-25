;;;; perf_gpuuma.lisp - deterministic perf-regression benchmark (core_perf_gpuuma):
;;;; Measures UMA in-place window reuse across a 600-present, 160 MiB working-set
;;;; draw workload vs UMA-dear (amdgpu userptr 6.4 us/MiB/submit) copy gating and
;;;; refused-span driver-probe suppression (#4231 Row 7).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defparameter *pgu-fail* 0)

(defun pgu-check (label got want)
  (if (equal got want)
      (format t "ok ~A (~S)~%" label got)
      (progn
        (incf *pgu-fail*)
        (format t "FAIL ~A got=~S want=~S~%" label got want))))

(defun pgu-main ()
  (let ((u (make-gpuuma)))
    ;; 1. Cheap UMA device: 80 x 2 MiB windows (160 MiB), 40 draws/present x 600 presents = 24,000 draws.
    ;;    Each draw reads a 64 KiB VB/IB range.  Expected: 80 one-time imports, 23,920 zero-copy hits!
    (gpuuma-configure u +gpuuma-model-uma+ +gpuuma-mode-auto+ 4096 0 +gpuuma-default-copy-ns-mib+)
    (gpuuma-reset u)
    (let ((map-lo #x10000000)
          (map-hi #x20000000)
          (next-h #xA0000)
          (sub 1))
      (dotimes (frame 600)
        (dotimes (d 40)
          (let* ((win (mod (+ (* frame 40) d) 80))
                 (addr (+ map-lo (* win #x200000) (* (mod d 8) #x10000)))
                 (act (gpuuma-plan u addr #x10000 map-lo map-hi +gpuuma-use-input+ 0 sub)))
            (when (= act +gpuuma-act-import+)
              (gpuuma-commit u (gu-plan-base u) (gu-plan-size u) next-h sub)
              (incf next-h))))
        (incf sub)
        (gpuuma-advance-present u))
      (pgu-check "UMA 160MiB working set: exactly 80 imports made" (gu-imports-made u) 80)
      (pgu-check "UMA 24000 draws: 23920 zero-copy hits" (gu-hits u) 23920)
      (pgu-check "UMA 24000 draws: 0 fallback copies" (gu-copies u) 0)
      (pgu-check "UMA bytes saved (23920 * 64 KiB)" (gu-bytes-saved u) (* 23920 #x10000))
      (pgu-check "UMA active windows retained = 80" (gu-active-count u) 80))

    ;; 2. UMA-dear device (amdgpu userptr 6.4 us/MiB * 380 submits/present):
    ;;    Cost predicate flags loss; all 1000 input/cbuf draws route cleanly to copy (0 dear imports),
    ;;    while GPU-written storage buffers stay in place.
    (gpuuma-configure u +gpuuma-model-uma-dear+ +gpuuma-mode-auto+ 4096
                      +gpuuma-dear-submit-ns-mib+ +gpuuma-default-copy-ns-mib+)
    (gpuuma-reset u)
    (pgu-check "UMA-dear cost gate flags 160MiB x 380 submits as loss"
               (gpuuma-import-loses-p u (* 160 #x100000) 380 (* 16 #x100000)) 1)
    (let ((map-lo #x10000000)
          (map-hi #x20000000))
      (dotimes (d 1000)
        (let ((addr (+ map-lo (* (mod d 80) #x200000))))
          (gpuuma-plan u addr #x10000 map-lo map-hi +gpuuma-use-input+ 0 (+ d 1))))
      (pgu-check "UMA-dear 1000 input draws: 0 imports requested" (gu-misses u) 0)
      (pgu-check "UMA-dear 1000 input draws: 1000 routed to copy" (gu-copies u) 1000)
      ;; Storage buffer still imports once and hits 99 times
      (let ((sto-act (gpuuma-plan u #x10000000 #x100000 map-lo map-hi +gpuuma-use-storage+ 0 1001)))
        (pgu-check "UMA-dear storage buffer still imports" sto-act +gpuuma-act-import+)
        (gpuuma-commit u (gu-plan-base u) (gu-plan-size u) #xB0001 1001))
      (dotimes (k 99)
        (gpuuma-plan u #x10000000 #x100000 map-lo map-hi +gpuuma-use-storage+ 0 (+ 1002 k)))
      (pgu-check "UMA-dear storage buffer 99 zero-copy hits" (gu-hits u) 99))

    ;; 3. Refused-span suppression: 1 driver failure suppresses 499 repeated driver probes
    (gpuuma-configure u +gpuuma-model-uma+ +gpuuma-mode-auto+ 4096 0 +gpuuma-default-copy-ns-mib+)
    (gpuuma-reset u)
    (let ((act (gpuuma-plan u #x30001000 #x4000 #x30000000 #x31000000 +gpuuma-use-input+ 0 1)))
      (pgu-check "refused window probes driver once" act +gpuuma-act-import+)
      (gpuuma-refuse u (gu-plan-base u) (gu-plan-size u)))
    (dotimes (k 499)
      (gpuuma-plan u #x30002000 #x4000 #x30000000 #x31000000 +gpuuma-use-input+ 0 (+ k 2)))
    (pgu-check "refused window suppresses 499 redundant probes" (gu-refused-skips u) 499)
    (pgu-check "refused window driver failures = 1" (gu-imports-failed u) 1)

    (format t "perf: gpuuma uma_imports=80 uma_hits=23920 dear_copies=1000 refused_skips=499~%")
    (when (> *pgu-fail* 0)
      (error "perf_gpuuma: ~D failure(s)" *pgu-fail*))))

(pgu-main)
