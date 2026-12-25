;;;; dx12synctargets.lisp - test DX12 GPU-resident pool skip on sync-targets / mx-flush-targets / mx-before-read.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(defparameter *test-wb-count* 0)
(defparameter *test-wb-last* 0)

(defun test-wb-slot (p slot)
  (declare (ignore p) (type (unsigned-byte 32) slot))
  (setq *test-wb-count* (+ *test-wb-count* 1)
        *test-wb-last* slot)
  nil)

(defun test-reset-counters ()
  (setq *test-wb-count* 0
        *test-wb-last* #xFFFFFFFF)
  nil)

(defun test-put-dirty-target (slot addr span)
  (core:rtcache-record slot (+ slot 1) 1 addr 64 64 1 1 0 256 0 span 0)
  (core:rtcache-mark-dirty (+ slot 1))
  nil)

(defun test-clear-targets ()
  (core:rtcache-reset)
  nil)

(defun run-dx12-sync-targets-test ()
  ;; Verify SM53 DXIL translator code buffer matches Vulkan's 8192-word capacity
  (assert (= (length (isel::mxdxil-code mxdx12::*mx-dx12-xl*)) (isel::mx-dx12-sm53 8192 4096)))
  (let ((p present:*present*)
        (res-addr #x10000000)
        (nonres-addr #x20000000)
        (span #x10000))
    (setf (present:pr-open p) 1)
    (mx-gpu-resident-reset)
    (test-clear-targets)

    ;; 1. No dirty targets -> 0 synced, real mx-flush-targets / mx-flush-all-targets safely no-op
    (test-reset-counters)
    (assert (= (present:present-dx12gfx-sync-targets p 0 0 test-wb-slot mxdx12::mx-dx12-non-resident-p) 0))
    (assert (= *test-wb-count* 0))
    (mx-flush-targets)
    (mx-flush-all-targets)
    (format t "no dirty target: ~D written back~%" *test-wb-count*)

    ;; 2. Register GPU-resident pool and dirty target inside it
    (mx-gpu-resident-add res-addr #x100000)
    (assert (= (mx-gpu-resident-p res-addr) 1))
    (assert (= (mx-gpu-resident-p nonres-addr) 0))
    (assert (= (if (mxdx12::mx-dx12-non-resident-p res-addr) 1 0) 0))
    (assert (= (if (mxdx12::mx-dx12-non-resident-p nonres-addr) 1 0) 1))
    (test-put-dirty-target 0 res-addr span)

    ;; Non-resident flush path must skip resident target and return 0 (no present-flush)
    (test-reset-counters)
    (assert (= (present:present-dx12gfx-sync-targets p 0 0 test-wb-slot mxdx12::mx-dx12-non-resident-p) 0))
    (assert (= *test-wb-count* 0))
    ;; Real mx-flush-targets must also skip slot 0 and avoid present-flush (safe with no live D3D12 device)
    (mx-flush-targets)
    (format t "a target in the resident pool, the pool left out: ~D written back~%" *test-wb-count*)

    ;; Include-resident path (mx-flush-all-targets) must sync slot 0 and return 1
    (test-reset-counters)
    (assert (= (present:present-dx12gfx-sync-targets p 0 0 test-wb-slot) 1))
    (assert (= *test-wb-count* 1))
    (assert (= *test-wb-last* 0))
    (format t "the pool taken in: ~D written back, slot ~D~%" *test-wb-count* *test-wb-last*)

    ;; Range read non-overlapping -> 0 synced
    (test-reset-counters)
    (assert (= (present:present-dx12gfx-sync-targets p #x30000000 #x1000 test-wb-slot) 0))
    (assert (= *test-wb-count* 0))
    (mx-before-read #x30000000 #x1000)
    (format t "a read beside it: ~D written back~%" *test-wb-count*)

    ;; Range read overlapping resident target -> 1 synced
    (test-reset-counters)
    (assert (= (present:present-dx12gfx-sync-targets p (+ res-addr #x1000) #x1000 test-wb-slot) 1))
    (assert (= *test-wb-count* 1))
    (assert (= *test-wb-last* 0))
    (format t "a read inside it: ~D written back, slot ~D~%" *test-wb-count* *test-wb-last*)

    ;; 3. Add a dirty non-resident target: non-resident flush writes back ONLY slot 1
    (test-put-dirty-target 1 nonres-addr span)
    (test-reset-counters)
    (assert (= (present:present-dx12gfx-sync-targets p 0 0 test-wb-slot mxdx12::mx-dx12-non-resident-p) 1))
    (assert (= *test-wb-count* 1))
    (assert (= *test-wb-last* 1))
    (format t "a second target outside the pool, the pool left out: ~D written back, slot ~D~%"
            *test-wb-count* *test-wb-last*)

    ;; 4. Remove resident range: non-resident flush now writes back both dirty targets
    (mx-gpu-resident-remove res-addr #x100000)
    (assert (= (mx-gpu-resident-p res-addr) 0))
    (test-reset-counters)
    (assert (= (present:present-dx12gfx-sync-targets p 0 0 test-wb-slot mxdx12::mx-dx12-non-resident-p) 2))
    (assert (= *test-wb-count* 2))
    (format t "the pool's range taken away: ~D written back~%" *test-wb-count*)

    ;; 5. Shared writeback tile sizing avoids 512x512 splitting for surfaces <= 16 MiB
    (assert (= (core:gfx-readback-tile-w 1920 1080 4) 1920))
    (assert (= (core:gfx-readback-tile-h 1920 1080 4) 1080))
    (assert (= (core:gfx-readback-tile-w 1280 720 4) 1280))
    (assert (= (core:gfx-readback-tile-h 1280 720 4) 720))
    (let ((tw (core:gfx-readback-tile-w 4096 4096 4))
          (th (core:gfx-readback-tile-h 4096 4096 4)))
      (assert (and (>= tw 1) (<= tw 4096) (>= th 1) (<= th 4096)))
      (assert (<= (* tw th 4) core:+gfx-writeback-limit+)))
    (format t "a 1920x1080 write-back's tile: ~Dx~D~%" (core:gfx-readback-tile-w 1920 1080 4)
            (core:gfx-readback-tile-h 1920 1080 4))

    ;; 6. mx-dx12-flush-targets defers all-resident compute writeback windows, flushes when any is non-resident
    (test-clear-targets)
    (gmmu-reset)
    (gmmu-map res-addr #x100010000 #x10000 0)
    (gmmu-map nonres-addr #x100020000 #x10000 0)
    (mx-gpu-resident-add res-addr #x100000)
    (present:gfx-win-wb-reset)
    (present:gfx-win-wb-record res-addr 512 4096)
    (mxdx12::mx-dx12-flush-targets p 0)
    (let ((keep-res (present:gfx-win-wb-count)))
      (present:gfx-win-wb-record nonres-addr 512 8192)
      (mxdx12::mx-dx12-flush-targets p 0)
      (let ((after-nonres (present:gfx-win-wb-count)))
        (present:gfx-win-wb-record res-addr 512 4096)
        (mxdx12::mx-dx12-flush-targets p 1)
        (let ((after-inc (present:gfx-win-wb-count)))
          (assert (= keep-res 1))
          (assert (= after-nonres 0))
          (assert (= after-inc 0))
          (format t "compute wb flush-targets: res-kept=~D nonres-flushed=~D inc-flushed=~D~%"
                  keep-res after-nonres after-inc))))

    (test-clear-targets)
    (mx-gpu-resident-reset)
    (setf (present:pr-open p) 0)
    t))

(run-dx12-sync-targets-test)
