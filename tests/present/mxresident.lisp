;; GPU-resident render targets (src/sys/nx/gpudraw.lisp, src/sys/nx/nvn/mem.lisp):
;;
;;   1. Registering [0x100000, 0x120000) via mx-gpu-resident-add keeps a dirty Vulkan target
;;      resident across mx-flush-targets (dirty stays 1, guest RAM keeps sentinel A5A5A5A5).
;;   2. Explicit mx-before-read on an overlapping range writes the GPU-resident target back
;;      to guest RAM (dirty -> 0, pixel = FF0000FF).
;;   3. mx-flush-all-targets (used by software compute) writes back a dirty GPU-resident target.
;;   4. mx-gpu-resident-remove restores normal mx-flush-targets writeback behavior.

(defpackage :present-mxresident-test
  (:use :cl :core :lib :dev.gpu.nvgpu :isa.nvsass)
  (:import-from :dev.gpu.nvgpu #:mx-method-index)
  (:export #:main))

(in-package :present-mxresident-test)

(defmacro mxi (name &rest idx) (apply #'mx-method-index :3d name idx))
(defun mxm (m v) (mx-3d-method 0 m v 1))

(defun show (label x)
  (declare (type (unsigned-byte 32) x))
  (host-write-string label) (host-write-string " ") (host-write-hex x 8) (host-newline))

(defun show-u64 (label x)
  (declare (type (unsigned-byte 64) x))
  (host-write-string label) (host-write-string " ") (host-write-udec x) (host-newline))

(defun gget (gva)
  (declare (type (unsigned-byte 64) gva))
  (wmem-read 32 (gmmu-translate gva)))

(defun gfill (gva words val)
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) words val))
  (let ((pa (gmmu-translate gva)))
    (declare (type (unsigned-byte 64) pa))
    (dotimes (i words)
      (wmem-write 32 (+ pa (* 4 i)) val)))
  nil)

(defun clear-target (gva w h fmt mem pitch-or-w r g b a)
  (declare (type (unsigned-byte 64) gva) (type (unsigned-byte 32) w h fmt mem pitch-or-w)
           (type single-float r g b a))
  (mxm (mxi set-ct-select) 1)
  (mxm #x200 (ldb (byte 8 32) gva))
  (mxm #x201 (ldb (byte 32 0) gva))
  (mxm #x202 pitch-or-w)
  (mxm #x203 h)
  (mxm #x204 fmt)
  (mxm #x205 mem)
  (mxm #x206 1)
  (mxm #x3F8 0) (mxm #x3F9 0) (mxm #x3FA 0) (mxm #x3FB 0)
  (mxm #x48A w) (mxm #x48B h) (mxm #x48C 1) (mxm #x54E 0)
  (mxm #x3FD (ash w 16))
  (mxm #x3FE (ash h 16))
  (mxm #x360 (f32-bits r))
  (mxm #x361 (f32-bits g))
  (mxm #x362 (f32-bits b))
  (mxm #x363 (f32-bits a))
  (mxm #x43E 0)
  (mxm #x674 #x3C)
  nil)

(define-entry main "main" ()
  (host-wmem-reserve 39)
  (maxwell-reset)
  (mx-3d-reset 0)
  (gmmu-map #x100000 #x2000100000 #x20000 0)
  (if (/= (present:present-open 64 32 2) 0)
      (progn (host-write-string "SKIP: no Vulkan device") (host-newline))
      (progn
        ;; 1. GPU-resident range stays on GPU across mx-flush-targets
        (mx-gpu-resident-add #x100000 #x20000)
        (gfill #x100000 256 #xA5A5A5A5)
        (clear-target #x100000 16 16 #xD5 (ash 1 12) 64 1.0 0.0 0.0 1.0)
        (mx-flush-targets)
        (show-u64 "dirty after sync flush" (present:rtcache-dirty-p))
        (show "ram after sync flush" (gget #x100000))

        ;; 2. Explicit mx-before-read writes back the GPU-resident target
        (mx-before-read #x100000 #x400)
        (show-u64 "dirty after before-read" (present:rtcache-dirty-p))
        (show "ram after before-read" (gget #x100000))

        ;; 3. mx-flush-all-targets flushes even GPU-resident targets (for software compute)
        (gfill #x100000 256 #xA5A5A5A5)
        (clear-target #x100000 16 16 #xD5 (ash 1 12) 64 0.0 1.0 0.0 1.0)
        (mx-flush-all-targets)
        (show-u64 "dirty after flush-all" (present:rtcache-dirty-p))
        (show "ram after flush-all" (gget #x100000))

        ;; 4. Removing GPU-resident range restores normal mx-flush-targets writeback
        (mx-gpu-resident-remove #x100000 #x20000)
        (gfill #x100000 256 #xA5A5A5A5)
        (clear-target #x100000 16 16 #xD5 (ash 1 12) 64 0.0 0.0 1.0 1.0)
        (mx-flush-targets)
        (show-u64 "dirty after remove+flush" (present:rtcache-dirty-p))
        (show "ram after remove+flush" (gget #x100000))

        ;; 5. mx-vk-sync-rt-before-read flushes dirty RT even when gfx-win-wb also holds a record at the address
        (gfill #x100000 256 #xA5A5A5A5)
        (clear-target #x100000 16 16 #xD5 (ash 1 12) 64 1.0 0.0 0.0 1.0)
        (present:gfx-win-wb-reset)
        (present:gfx-win-wb-record #x100000 #x400 256)
        (dev.gpu.nvgpu::mx-vk-sync-rt-before-read #x100000 #x400)
        (show-u64 "dirty after wb-hit sync-rt" (present:rtcache-dirty-p))
        (show "ram after wb-hit sync-rt" (gget #x100000))
        (present:gfx-win-wb-reset)

        ;; 6. Active pool span + gfx-win-wb-span-from tracking for indexed indirect draws
        (mx-pool-range-reset)
        (mx-pool-range-add #x100000 #x20000)
        (show-u64 "pool span at base+0x1000" (mx-pool-span-from #x101000))
        (mx-pool-range-remove #x100000 #x20000)
        (show-u64 "pool span after remove" (mx-pool-span-from #x101000))
        (present:gfx-win-wb-reset)
        (present:gfx-win-wb-record #x100000 #x1000 0)
        (present:gfx-win-wb-record #x100800 #x400 4096)
        (show-u64 "wb span clamped before overlap" (present:gfx-win-wb-span-from #x100200))
        (show-u64 "wb span in newer window" (present:gfx-win-wb-span-from #x100800))
        (present:gfx-win-wb-reset)

        ;; 7. mx-comp-tic-surf-fmt covers X8B8G8R8 (#x07) and B8G8R8A8 swizzle (format-less 12)
        (let ((pa (gmmu-translate #x100000)))
          (declare (type (unsigned-byte 64) pa))
          (setq dev.gpu.nvgpu::*mx-launch-tex-pool* #x100000
                dev.gpu.nvgpu::*mx-launch-tex-max* 8)
          ;; TIC 0: RGBX8_UNORM (comps=#x07, unorm, RGBA swizzle) -> 4
          (wmem-write 32 pa #x58D24907)
          ;; TIC 1: BGRX8_UNORM (comps=#x07, unorm, BGRA swizzle: x=in-b=4, y=in-g=3, z=in-r=2, w=in-a=5) -> 12
          (wmem-write 32 (+ pa 32) #x54E24907)
          ;; TIC 2: B8G8R8A8_UNORM (comps=#x08, unorm, BGRA swizzle) -> 12
          (wmem-write 32 (+ pa 64) #x54E24908)
          ;; TIC 3: RGBX8_UINT (comps=#x07, uint, RGBA swizzle) -> 11
          (wmem-write 32 (+ pa 96) #x58D49207)
          (show-u64 "tic fmt rgbx8_unorm" (dev.gpu.nvgpu::mx-comp-tic-surf-fmt 0 0))
          (show-u64 "tic fmt bgrx8_unorm" (dev.gpu.nvgpu::mx-comp-tic-surf-fmt 0 1))
          (show-u64 "tic fmt bgra8_unorm" (dev.gpu.nvgpu::mx-comp-tic-surf-fmt 0 2))
          (show-u64 "tic fmt rgbx8_uint" (dev.gpu.nvgpu::mx-comp-tic-surf-fmt 0 3))
          (setq dev.gpu.nvgpu::*mx-launch-tex-pool* 0
                dev.gpu.nvgpu::*mx-launch-tex-max* 0))

        ;; 8. mx-gpu-resident-span-p MRU hit/miss, outer-bounds reject, and add/remove/reset invalidation
        (mx-gpu-resident-reset)
        (let ((ok 1))
          (declare (type (unsigned-byte 64) ok))
          (when (/= (mx-gpu-resident-span-p #x100000 #x1000) 0) (setq ok 0))
          (mx-gpu-resident-add #x100000 #x10000)
          (mx-gpu-resident-add #x200000 #x10000)
          ;; outer-bounds reject below first and above last
          (when (/= (mx-gpu-resident-span-p #x80000 #x1000) 0) (setq ok 0))
          (when (/= (mx-gpu-resident-span-p #x208000 #x10000) 0) (setq ok 0))
          ;; miss in gap between ranges
          (when (/= (mx-gpu-resident-span-p #x180000 #x1000) 0) (setq ok 0))
          ;; populate MRU on first range, then hit MRU, then switch MRU to second range
          (when (/= (mx-gpu-resident-span-p #x101000 #x2000) 1) (setq ok 0))
          (when (/= (mx-gpu-resident-span-p #x104000 #x1000) 1) (setq ok 0))
          (when (/= (mx-gpu-resident-span-p #x202000 #x2000) 1) (setq ok 0))
          (when (/= (mx-gpu-resident-span-p #x204000 #x1000) 1) (setq ok 0))
          ;; remove invalidates MRU cache immediately
          (mx-gpu-resident-remove #x200000 #x10000)
          (when (/= (mx-gpu-resident-span-p #x202000 #x2000) 0) (setq ok 0))
          ;; add invalidates MRU cache and accepts new range
          (when (/= (mx-gpu-resident-span-p #x101000 #x1000) 1) (setq ok 0))
          (mx-gpu-resident-add #x300000 #x10000)
          (when (/= (mx-gpu-resident-span-p #x301000 #x1000) 1) (setq ok 0))
          ;; reset invalidates MRU cache
          (mx-gpu-resident-reset)
          (when (/= (mx-gpu-resident-span-p #x301000 #x1000) 0) (setq ok 0))
          (show-u64 "resident span mru ok" ok))

        ;; 9. mx-bytes-hash determinism, 1-byte flip sensitivity (start/middle/end/unaligned/cross-page), unmapped pages
        (let ((hok 1))
          (declare (type (unsigned-byte 64) hok))
          (gmmu-map #x500000 #x2000500000 #x3000 0) ; 3 contiguous pages
          (dotimes (i #x3000)
            (wmem-write 8 (+ #x2000500000 i) (logand (+ (* i 37) 11) #xFF)))
          (let* ((h0 (dev.gpu.nvgpu::mx-bytes-hash #x500000 #x2417))
                 (h1 (dev.gpu.nvgpu::mx-bytes-hash #x500000 #x2417)))
            (declare (type (unsigned-byte 64) h0 h1))
            (when (or (= h0 0) (/= h0 h1)) (setq hok 0))
            ;; Flip 1 byte at start, 32B-lane positions, cross-page, and end
            (flet ((chk-flip (off)
                     (declare (type (unsigned-byte 64) off))
                     (let* ((pa (+ #x2000500000 off))
                            (orig (wmem-read 8 pa))
                            (diff 0))
                       (declare (type (unsigned-byte 64) pa diff) (type (unsigned-byte 8) orig))
                       (wmem-write 8 pa (logxor orig #x80))
                       (setq diff (if (/= (dev.gpu.nvgpu::mx-bytes-hash #x500000 #x2417) h0) 1 0))
                       (wmem-write 8 pa orig)
                       diff)))
              (setq hok (logand hok (chk-flip 0) (chk-flip 7) (chk-flip 8) (chk-flip 15)
                                (chk-flip 16) (chk-flip 24) (chk-flip 31) (chk-flip 32)
                                (chk-flip #x1000) (chk-flip #x1013) (chk-flip #x2416))))
            ;; Unaligned start + cross-page flip sensitivity
            (let ((hu0 (dev.gpu.nvgpu::mx-bytes-hash #x500003 #x2105)))
              (declare (type (unsigned-byte 64) hu0))
              (when (/= hu0 (dev.gpu.nvgpu::mx-bytes-hash #x500003 #x2105)) (setq hok 0))
              (let ((orig (wmem-read 8 #x2000501002)))
                (declare (type (unsigned-byte 8) orig))
                (wmem-write 8 #x2000501002 (logxor orig 1))
                (when (= (dev.gpu.nvgpu::mx-bytes-hash #x500003 #x2105) hu0) (setq hok 0))
                (wmem-write 8 #x2000501002 orig)))
            ;; Unmapped tail page produces deterministic non-zero hash without error
            (let ((hm0 (dev.gpu.nvgpu::mx-bytes-hash #x502800 #x1800))
                  (hm1 (dev.gpu.nvgpu::mx-bytes-hash #x502800 #x1800))
                  (hm2 (dev.gpu.nvgpu::mx-bytes-hash #x503000 #x1000)))
              (declare (type (unsigned-byte 64) hm0 hm1 hm2))
              (when (or (= hm0 0) (/= hm0 hm1) (= hm2 0)) (setq hok 0))))
          (gmmu-unmap #x500000 #x3000 0 0)
          ;; Run-cache invariance across a 1 MiB boundary inside a contiguous 2 MiB pool
          (gmmu-map #x1000000 #x20000000 #x200000 0)
          (dotimes (i #x3000)
            (wmem-write 8 (+ #x200FF000 i) (logand (+ (* i 53) 7) #xFF)))
          (dev.gpu.nvgpu::gmmu-tlb-invalidate)
          (let ((h1 (dev.gpu.nvgpu::mx-bytes-hash #x10FF000 #x2000))
                (h1u (dev.gpu.nvgpu::mx-bytes-hash #x10FF004 #x2000)))
            (declare (type (unsigned-byte 64) h1 h1u))
            (dev.gpu.nvgpu::gmmu-tlb-invalidate)
            (dev.gpu.nvgpu::gmmu-translate-run #x1000000 #x100000)
            (let ((h2 (dev.gpu.nvgpu::mx-bytes-hash #x10FF000 #x2000))
                  (h2u (dev.gpu.nvgpu::mx-bytes-hash #x10FF004 #x2000)))
              (declare (type (unsigned-byte 64) h2 h2u))
              (when (or (/= h2 h1) (/= h2u h1u)) (setq hok 0))))
          (gmmu-unmap #x1000000 #x200000 0 0)
          (show-u64 "bytes hash unit ok" hok))
        (present:present-close))))
