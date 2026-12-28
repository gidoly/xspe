;;;; tic_pool_bounds.lisp - verify O(1) active TIC/TSC pool envelope [lo, hi), overlap hit/miss, and reset.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(host-wmem-reserve 39)

(defun assert-eq (what got want)
  (unless (equal got want)
    (error "tic_pool_bounds FAIL ~A: got ~S want ~S" what got want)))

;; 1. After maxwell-reset, envelope is empty and overlap fast-exits with 0
(maxwell-reset)
(assert-eq "reset lo" *mx-tic-tsc-lo* #xFFFFFFFFFFFFFFFF)
(assert-eq "reset hi" *mx-tic-tsc-hi* 0)
(assert-eq "empty overlap" (mx-tic-tsc-pool-overlaps-p #x100000 #x1000) 0)

;; 2. 3D TIC pool method dispatch updates [lo, hi) and detects exact hit/miss boundaries
;;    TIC pool at #x100000, max-idx=7 => 8 * 32 = 256 bytes = [#x100000, #x100100)
(mx-3d-method 0 (mxr :3d set-tex-header-pool-a) 0 0)
(mx-3d-method 0 (mxr :3d set-tex-header-pool-b) #x100000 0)
(mx-3d-method 0 (mxr :3d set-tex-header-pool-c) 7 1)
(assert-eq "3d tic lo" *mx-tic-tsc-lo* #x100000)
(assert-eq "3d tic hi" *mx-tic-tsc-hi* #x100100)
(assert-eq "zero bytes" (mx-tic-tsc-pool-overlaps-p #x100020 0) 0)
(assert-eq "strictly below" (mx-tic-tsc-pool-overlaps-p #x0F0000 #x1000) 0)
(assert-eq "abutting below" (mx-tic-tsc-pool-overlaps-p #x0FFFF0 #x10) 0)
(assert-eq "overlap left edge" (mx-tic-tsc-pool-overlaps-p #x0FFFF0 #x11) 1)
(assert-eq "overlap interior" (mx-tic-tsc-pool-overlaps-p #x100040 #x20) 1)
(assert-eq "overlap right edge" (mx-tic-tsc-pool-overlaps-p #x1000FF #x10) 1)
(assert-eq "abutting above" (mx-tic-tsc-pool-overlaps-p #x100100 #x10) 0)
(assert-eq "strictly above" (mx-tic-tsc-pool-overlaps-p #x200000 #x1000) 0)

;; 3. 3D TSC pool at disjoint range expands [lo, hi); gap between pools returns 0 (exact check)
;;    TSC pool at #x300000, max-idx=3 => 4 * 32 = 128 bytes = [#x300000, #x300080)
(mx-3d-method 0 (mxr :3d set-tex-sampler-pool-a) 0 0)
(mx-3d-method 0 (mxr :3d set-tex-sampler-pool-b) #x300000 0)
(mx-3d-method 0 (mxr :3d set-tex-sampler-pool-c) 3 1)
(assert-eq "3d tic+tsc lo" *mx-tic-tsc-lo* #x100000)
(assert-eq "3d tic+tsc hi" *mx-tic-tsc-hi* #x300080)
(assert-eq "gap between pools" (mx-tic-tsc-pool-overlaps-p #x200000 #x1000) 0)
(assert-eq "overlap tsc pool" (mx-tic-tsc-pool-overlaps-p #x300020 #x20) 1)

;; 4. Non-zero channel 3D pool expands [lo, hi) downward
(let ((ch 3))
  (setf (aref *sp-used* ch) 1)
  (mx-3d-method ch (mxr :3d set-tex-header-pool-a) 0 0)
  (mx-3d-method ch (mxr :3d set-tex-header-pool-b) #x080000 0)
  (mx-3d-method ch (mxr :3d set-tex-header-pool-c) 1 1)
  (assert-eq "ch3 lo" *mx-tic-tsc-lo* #x080000)
  (assert-eq "ch3 hi" *mx-tic-tsc-hi* #x300080)
  (assert-eq "ch3 overlap" (mx-tic-tsc-pool-overlaps-p #x080010 #x10) 1)
  (assert-eq "below ch3" (mx-tic-tsc-pool-overlaps-p #x070000 #x100) 0))

;; 5. Compute QMD launch updates *mx-launch-tex-pool*/*mx-launch-smp-pool* and expands [lo, hi)
(gmmu-map #x500000 #x2000000 #x1000 0)
(setf (reg-comp 0 set-tex-header-pool-a) 0
      (reg-comp 0 set-tex-header-pool-b) #x600000
      (reg-comp 0 set-tex-header-pool-c) 15
      (reg-comp 0 set-tex-sampler-pool-a) 0
      (reg-comp 0 set-tex-sampler-pool-b) #x700000
      (reg-comp 0 set-tex-sampler-pool-c) 7)
(mx-launch-at 0 #x500000)
(assert-eq "compute hi" *mx-tic-tsc-hi* #x700100)
(assert-eq "compute tic overlap" (mx-tic-tsc-pool-overlaps-p #x600100 #x20) 1)
(assert-eq "compute tsc overlap" (mx-tic-tsc-pool-overlaps-p #x700080 #x20) 1)
(assert-eq "above compute tsc" (mx-tic-tsc-pool-overlaps-p #x700100 #x20) 0)

;; 6. maxwell-reset clears envelope and re-setting identical 3D pool values still updates [lo, hi)
(maxwell-reset)
(assert-eq "post-reset lo" *mx-tic-tsc-lo* #xFFFFFFFFFFFFFFFF)
(assert-eq "post-reset hi" *mx-tic-tsc-hi* 0)
(assert-eq "post-reset overlap" (mx-tic-tsc-pool-overlaps-p #x100020 #x20) 0)
(mx-3d-method 0 (mxr :3d set-tex-header-pool-a) 0 0)
(mx-3d-method 0 (mxr :3d set-tex-header-pool-b) #x100000 0)
(mx-3d-method 0 (mxr :3d set-tex-header-pool-c) 7 1)
(assert-eq "re-set after reset lo" *mx-tic-tsc-lo* #x100000)
(assert-eq "re-set after reset hi" *mx-tic-tsc-hi* #x100100)
(assert-eq "re-set after reset overlap" (mx-tic-tsc-pool-overlaps-p #x100020 #x20) 1)

(format t "tic_pool_bounds: PASS~%")
