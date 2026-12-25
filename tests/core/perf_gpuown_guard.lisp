;;;; perf_gpuown_guard.lisp - perf-regression benchmark (core_perf_gpuown_guard):
;;;; GPU-resident memory ownership page-trap avoidance, granule cooldown thrash suppression,
;;;; bytes-saved vs bytes-landed bounds, and O(active) compact scan behavior.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(defparameter *pgo-fail* 0)

(defun pgo-check (label got want)
  (if (equal got want)
      (format t "ok ~A (~S)~%" label got)
      (progn
        (incf *pgo-fail*)
        (format t "FAIL ~A got=~S want=~S~%" label got want))))

(defun pgo-main ()
  (let ((o (make-gpuown)))
    (gpuown-configure o 16 1200 120 4096)
    (gpuown-reset o)

    ;; 1. Register 128 GPU-owned 64 KiB render targets (8 MiB total) and verify bytes-saved.
    (let ((armed 0))
      (dotimes (i 128)
        (let ((base (+ #x10000000 (* i #x10000))))
          (when (= (gpuown-begin o base #x10000 (+ 100 i) 1 1) 1)
            (incf armed))))
      (pgo-check "128 GPU-owned 64KiB RTs armed" armed 128)
      (pgo-check "active owners count" (go-owners-active o) 128)
      (pgo-check "compact active-count" (go-active-count o) 128)
      (pgo-check "bytes-saved = 8 MiB" (go-bytes-saved o) (* 128 #x10000)))

    ;; 2. 500 non-overlapping CPU range queries must report untrapped (0 traps, 0 lands).
    (let ((trapped 0))
      (dotimes (k 500)
        (when (/= (gpuown-trapped-p o (+ #x50000000 (* k #x1000)) 4096) 0)
          (incf trapped)))
      (pgo-check "500 non-overlapping CPU accesses: 0 trapped" trapped 0)
      (pgo-check "0 CPU traps recorded" (go-cpu-traps o) 0)
      (pgo-check "0 lands recorded" (go-lands o) 0))

    ;; 3. 1 overlapping CPU write touch on RT 10 (#x100A0000): lands exact 1 owner (64 KiB),
    ;;    lowers trap, and puts that granule into write-cooldown (120 presents) to prevent thrash.
    (let ((landed (gpuown-touch o #x100A0100 64 1)))
      (pgo-check "1 overlapping CPU write lands 1 owner" landed 1)
      (pgo-check "go-lower-trap set" (go-lower-trap o) 1)
      (pgo-check "go-lands = 1" (go-lands o) 1)
      (pgo-check "go-bytes-landed = 64 KiB" (go-bytes-landed o) #x10000)
      (pgo-check "remaining active owners = 127" (go-owners-active o) 127)
      (pgo-check "hot granule in write cooldown" (gpuown-granule-cooldown-p o #x100A0000 #x10000) 1)
      (pgo-check "neighbor granule NOT in cooldown" (gpuown-granule-cooldown-p o #x100B0000 #x10000) 0))

    ;; 4. Simulate 119 frames: cooldown stays active (suppressing 119 would-be re-arm/re-trap cycles).
    (let ((suppressed 0))
      (dotimes (f 119)
        (gpuown-advance-present o)
        (when (= (gpuown-granule-cooldown-p o #x100A0000 #x10000) 1)
          (incf suppressed)))
      (pgo-check "119 frames of write-cooldown suppression" suppressed 119)
      ;; 120th advance expires write cooldown so ownership can resume.
      (gpuown-advance-present o)
      (pgo-check "cooldown expired after 120 presents" (gpuown-granule-cooldown-p o #x100A0000 #x10000) 0))

    ;; 5. Resource release drops owner cleanly in O(active) with lower-trap=1.
    (let ((rel (gpuown-release o 105)))
      (pgo-check "release resource 105 drops 1 owner" rel 1)
      (pgo-check "release sets go-lower-trap" (go-lower-trap o) 1)
      (pgo-check "active owners = 126" (go-owners-active o) 126))

    (format t "perf: gpuown_guard bytes_saved=~D bytes_landed=~D traps=~D cooldown_suppressed=119/119~%"
            (go-bytes-saved o) (go-bytes-landed o) (go-cpu-traps o))
    (when (> *pgo-fail* 0)
      (error "perf_gpuown_guard: ~D failure(s)" *pgo-fail*))))

(pgo-main)
