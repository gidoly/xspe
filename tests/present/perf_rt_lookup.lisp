;;;; perf_rt_lookup.lisp - perf-regression benchmark (present_perf_rt_lookup):
;;;; RT-lookup O(1) address-chain/MRU hits, sub-rect crop write-gen gating,
;;;; 2D-array slice copy caching, and sRGB/D24S8 format-alias matching.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *prt-fail* 0)
(defparameter *prt-next-img* 1000)
(defparameter *prt-tex-allocs* 0)
(defparameter *prt-tex-frees* 0)
(defparameter *prt-crop-refreshes* 0)
(defparameter *prt-crop-bytes* 0)
(defparameter *prt-slice-copies* 0)
(defparameter *prt-end-passes* 0)

(defun prt-check (label got want)
  (if (equal got want)
      (format t "ok ~A (~S)~%" label got)
      (progn
        (incf *prt-fail*)
        (format t "FAIL ~A got=~S want=~S~%" label got want))))

(defun prt-check-le (label got bound)
  (if (<= got bound)
      (format t "ok ~A (~D <= ~D)~%" label got bound)
      (progn
        (incf *prt-fail*)
        (format t "FAIL ~A got=~D > bound=~D~%" label got bound))))

(setf (symbol-function 'present-surface-vk-format) (lambda (code) code))
(setf (symbol-function 'present-end-pass)
      (lambda (p) (declare (ignore p)) (incf *prt-end-passes*) nil))
(setf (symbol-function 'present-frame)
      (lambda (p) (declare (ignore p)) nil))
(setf (symbol-function 'host-vkp-image-use)
      (lambda (img use) (declare (ignore img use)) nil))
(setf (symbol-function 'host-vkp-image-free)
      (lambda (img) (declare (ignore img)) (incf *prt-tex-frees*) nil))
(setf (symbol-function 'present-tex-views-drop)
      (lambda (p img) (declare (ignore p img)) nil))
(setf (symbol-function 'host-vkp-texture)
      (lambda (w h d layers levels vkfmt flags)
        (declare (ignore w h d layers levels vkfmt flags))
        (incf *prt-tex-allocs*)
        (incf *prt-next-img*)))
(setf (symbol-function 'present-refresh-crop)
      (lambda (p rt-image crop w h tb)
        (declare (ignore p rt-image))
        (incf *prt-crop-refreshes*)
        (incf *prt-crop-bytes* (* w h tb))
        crop))
(setf (symbol-function 'host-vkp-copy-image-slice)
      (lambda (arr slice src w h)
        (declare (ignore arr slice src w h))
        (incf *prt-slice-copies*)
        nil))

(defun prt-reset-counters ()
  (setq *prt-tex-allocs* 0
        *prt-tex-frees* 0
        *prt-crop-refreshes* 0
        *prt-crop-bytes* 0
        *prt-slice-copies* 0
        *prt-end-passes* 0))

(defun prt-main ()
  (let* ((p (make-present))
         (g (make-gfx))
         (fmt-rgba (vk-value VK_FORMAT_R8G8B8A8_UNORM))
         (fmt-srgb (vk-value VK_FORMAT_R8G8B8A8_SRGB))
         (fmt-d24 (vk-value VK_FORMAT_D24_UNORM_S8_UINT))
         (kind-2d (gfx-code texture-kind d2))
         (kind-arr (gfx-code texture-kind d2-array)))
    (present-reset-common p)
    (rtcache-reset)
    (present-reset-caches)
    (prt-reset-counters)

    ;; 1. Populate 64 distinct 2D render targets and verify 1000 RT-lookup hits with 0 copies/allocs.
    (dotimes (i 64)
      (let ((addr (+ #x10000000 (* i #x40000)))
            (img (+ 100 i)))
        (present-target-store p addr 256 256 fmt-rgba img 1)
        (rtcache-record i img 1 addr 256 256 fmt-rgba fmt-rgba 0 1024 0 (* 256 256 4) 0)))
    (let ((hits 0))
      (dotimes (r 1000)
        (let* ((idx (mod r 64))
               (addr (+ #x10000000 (* idx #x40000))))
          (multiple-value-bind (hit img)
              (present-tex-rt-lookup p g addr kind-2d 256 256 1 1 1 fmt-rgba 4 0 0 0)
            (when (and (= hit 1) (= img (+ 100 idx))) (incf hits)))))
      (prt-check "full-2d 1000 RT-lookup hits" hits 1000)
      (prt-check "full-2d 0 crop refreshes" *prt-crop-refreshes* 0)
      (prt-check "full-2d 0 tex allocs" *prt-tex-allocs* 0)
      (prt-check "full-2d 0 end-pass syncs" *prt-end-passes* 0))

    ;; 2. Format-alias lookup: sRGB view of UNORM target & D24S8 alias hit with 0 fallback copies.
    (present-target-store p #x20000000 128 128 fmt-d24 500 1)
    (rtcache-record 64 500 1 #x20000000 128 128 fmt-d24 fmt-d24 0 512 0 (* 128 128 4) 1)
    (multiple-value-bind (h-srgb i-srgb)
        (present-tex-rt-lookup p g #x10000000 kind-2d 256 256 1 1 1 fmt-srgb 4 0 0 0)
      (prt-check "sRGB alias hit" (list h-srgb i-srgb) '(1 100)))
    (multiple-value-bind (h-d24 i-d24)
        (present-tex-rt-lookup p g #x20000000 kind-2d 128 128 1 1 1 fmt-rgba 4 0 1 0)
      (prt-check "D24S8 alias hit" (list h-d24 i-d24) '(1 500)))
    (prt-check "format-alias 0 copies" *prt-crop-refreshes* 0)

    ;; 3. Sub-rect crop (128x128 from 256x256 target): 1 initial refresh, 0 on 200 cached hits,
    ;;    exact 1 refresh after rtcache-mark-dirty-box bumps write-gen.
    (prt-reset-counters)
    (let ((crop-img 0) (hits 0))
      (dotimes (k 201)
        (multiple-value-bind (hit img)
            (present-tex-rt-lookup p g #x10000000 kind-2d 128 128 1 1 1 fmt-rgba 4 0 0 0)
          (when (= k 0) (setq crop-img img))
          (when (and (= hit 1) (= img crop-img) (/= img 0)) (incf hits))))
      (prt-check "sub-rect crop 201 hits" hits 201)
      (prt-check "sub-rect crop 1 alloc" *prt-tex-allocs* 1)
      (prt-check "sub-rect crop 1 refresh before write" *prt-crop-refreshes* 1)
      (prt-check "sub-rect crop bytes (128x128x4)" *prt-crop-bytes* (* 128 128 4))
      ;; Bump RT write-gen via dirty box -> exact 1 refresh on next 50 lookups.
      (rtcache-mark-dirty-box *rtcache* 0 0 0 64 64)
      (dotimes (k 50)
        (present-tex-rt-lookup p g #x10000000 kind-2d 128 128 1 1 1 fmt-rgba 4 0 0 0))
      (prt-check "sub-rect crop exact 1 refresh after write-gen bump" *prt-crop-refreshes* 2)
      (prt-check "sub-rect crop still 1 alloc (reused)" *prt-tex-allocs* 1))

    ;; 4. 2D-array slice copy (4 separate 64x64 RT slices): 1 initial 4-slice copy + 1 end-pass,
    ;;    0 copies on 200 repeat lookups, exact 4 slice copies after 1 slice write-gen bump.
    (prt-reset-counters)
    (let ((base #x30000000) (stride #x4000))
      (dotimes (s 4)
        (let ((addr (+ base (* s stride)))
              (img (+ 700 s))
              (slot (+ 70 s)))
          (present-target-store p addr 64 64 fmt-rgba img 1)
          (rtcache-record slot img 1 addr 64 64 fmt-rgba fmt-rgba 0 256 0 (* 64 64 4) 0)))
      (let ((arr-img 0) (hits 0))
        (dotimes (k 201)
          (multiple-value-bind (hit img)
              (present-tex-rt-lookup p g base kind-arr 64 64 1 4 1 fmt-rgba 4 0 0 stride)
            (when (= k 0) (setq arr-img img))
            (when (and (= hit 1) (= img arr-img) (/= img 0)) (incf hits))))
        (prt-check "2d-array 201 hits" hits 201)
        (prt-check "2d-array 1 array alloc" *prt-tex-allocs* 1)
        (prt-check "2d-array 4 initial slice copies" *prt-slice-copies* 4)
        (prt-check "2d-array 1 initial end-pass sync" *prt-end-passes* 1)
        ;; Mutate slice 2 -> exact 4 more slice copies + 1 end-pass on next 50 lookups.
        (rtcache-mark-dirty-box *rtcache* 72 0 0 32 32)
        (dotimes (k 50)
          (present-tex-rt-lookup p g base kind-arr 64 64 1 4 1 fmt-rgba 4 0 0 stride))
        (prt-check "2d-array 8 total slice copies after 1 slice dirty" *prt-slice-copies* 8)
        (prt-check "2d-array 2 total end-pass syncs" *prt-end-passes* 2)))

    ;; 5. Deterministic probe-step bound for rtcache-write-gen lookups across the whole run.
    (prt-check-le "rtcache probe steps bounded" (rtc-probe-steps *rtcache*) 3000)
    (format t "perf: rt_lookup full_hits=1000 crop_refreshes=2/251 slice_copies=8/251 end_passes=2 probe_steps=~D~%"
            (rtc-probe-steps *rtcache*))
    (when (> *prt-fail* 0)
      (error "perf_rt_lookup: ~D failure(s)" *prt-fail*))))

(prt-main)
