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
(defparameter *prt-mip-copies* 0)
(defparameter *prt-mip-copy-fail* 0)
(defparameter *prt-mip-copy-call* 0)
(defparameter *prt-mip-copy-fail-at* -1)
(defparameter *prt-img-uses* 0)
(defparameter *prt-img-gen* 1)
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
      (lambda (img use) (declare (ignore img use)) (incf *prt-img-uses*) nil))
(setf (symbol-function 'host-vkp-image-gen)
      (lambda (img) (declare (ignore img)) *prt-img-gen*))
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
(setf (symbol-function 'host-vkp-copy-image-mip)
      (lambda (dst sub src w h)
        (declare (ignore dst sub src w h))
        (let ((idx *prt-mip-copy-call*))
          (incf *prt-mip-copy-call*)
          (if (or (/= *prt-mip-copy-fail* 0) (= idx *prt-mip-copy-fail-at*))
              0
              (progn (incf *prt-mip-copies*) 1)))))

(defun prt-reset-counters ()
  (setq *prt-tex-allocs* 0
        *prt-tex-frees* 0
        *prt-crop-refreshes* 0
        *prt-crop-bytes* 0
        *prt-slice-copies* 0
        *prt-mip-copies* 0
        *prt-mip-copy-fail* 0
        *prt-mip-copy-call* 0
        *prt-mip-copy-fail-at* -1
        *prt-img-uses* 0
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

    ;; 5. Hybrid Vulkan RT overlay: hit, memoized repeat (0 extra copies/end-pass/image-use),
    ;;    host-vkp-image-gen bump re-copy, copy-failure rollback, and multi-layer RT refusal.
    (prt-reset-counters)
    (let* ((obase #x40000000)
           (ostride #x100000)
           (osize (* 2 ostride))
           (oimg 900)
           (om0 801)
           (om1 802)
           (slot (texcache-find obase fmt-rgba 128 128 2 2 0 1 512 osize)))
      (texcache-set-image slot oimg)
      (texcache-uploaded slot)
      (texcache-clear-dirty slot)
      (present-target-store p (+ obase #x00000) 128 128 fmt-rgba om0 1)
      (present-target-store p (+ obase #x10000) 64 64 fmt-rgba om1 1)
      (rtcache-record 80 om0 1 (+ obase #x00000) 128 128 fmt-rgba fmt-rgba 0 512 0 #x10000 0)
      (rtcache-record 81 om1 1 (+ obase #x10000) 64 64 fmt-rgba fmt-rgba 0 256 0 #x4000 0)
      (gfx-rt-mip-offs-reset)
      (gfx-rt-mip-offs-set 0 #x00000)
      (gfx-rt-mip-offs-set 1 #x10000)
      (multiple-value-bind (h1 i1)
          (present-tex-rt-overlay p g obase fmt-rgba 128 128 1 2 2 0 1 512 osize fmt-rgba ostride 0)
        (prt-check "vk hybrid RT overlay initial hit" (list h1 i1) (list 1 oimg)))
      (multiple-value-bind (h2 i2)
          (present-tex-rt-overlay p g obase fmt-rgba 128 128 1 2 2 0 1 512 osize fmt-rgba ostride 0)
        (prt-check "vk hybrid RT overlay memoized repeat" (list h2 i2) (list 1 oimg)))
      (prt-check "vk hybrid RT overlay 2 mip copies total" *prt-mip-copies* 2)
      (prt-check "vk hybrid RT overlay 1 end-pass total" *prt-end-passes* 1)
      (prt-check "vk hybrid RT overlay 1 image-use total" *prt-img-uses* 1)
      ;; Bumping host-vkp-image-gen forces re-copy even with unchanged rtcache write-gen.
      (incf *prt-img-gen*)
      (multiple-value-bind (h3 i3)
          (present-tex-rt-overlay p g obase fmt-rgba 128 128 1 2 2 0 1 512 osize fmt-rgba ostride 0)
        (prt-check "vk hybrid RT overlay re-copies on host-vkp-image-gen bump" (list h3 i3) (list 1 oimg)))
      (prt-check "vk hybrid RT overlay 4 mip copies after image-gen bump" *prt-mip-copies* 4)
      ;; Copy failure must clear rt-gen, keep dirty range, and return (values 0 0).
      (texcache-mark-dirty slot obase (+ obase #x1000))
      (setq *prt-mip-copy-fail* 1)
      (multiple-value-bind (hf imgf)
          (present-tex-rt-overlay p g obase fmt-rgba 128 128 1 2 2 0 1 512 osize fmt-rgba ostride 0)
        (prt-check "vk hybrid RT overlay bails on copy failure" (list hf imgf) '(0 0)))
      (prt-check "vk hybrid RT overlay copy failure leaves rt-gen 0" (texcache-rt-gen slot) 0)
      (prt-check "vk hybrid RT overlay copy failure keeps dirty range" (< (texcache-dirty-lo slot) (texcache-dirty-hi slot)) t)
      (setq *prt-mip-copy-fail* 0)
      (texcache-clear-dirty slot)
      ;; Copy failure at k > 0 must restore image layout, mark full dirty, clear rt-gen, and bail.
      (let ((uses-before *prt-img-uses*))
        (setq *prt-mip-copy-call* 0 *prt-mip-copy-fail-at* 1)
        (multiple-value-bind (hf2 imgf2)
            (present-tex-rt-overlay p g obase fmt-rgba 128 128 1 2 2 0 1 512 osize fmt-rgba ostride 0)
          (prt-check "vk hybrid RT overlay bails on k>0 copy failure" (list hf2 imgf2) '(0 0)))
        (prt-check "vk hybrid RT overlay k>0 copy failure restores layout" (- *prt-img-uses* uses-before) 1)
        (prt-check "vk hybrid RT overlay k>0 copy failure marks full dirty"
                   (and (= (texcache-dirty-lo slot) 0) (= (texcache-dirty-hi slot) #xFFFFFFFFFFFFFFFF)) t)
        (prt-check "vk hybrid RT overlay k>0 copy failure clears rt-gen" (texcache-rt-gen slot) 0)
        (setq *prt-mip-copy-fail-at* -1)
        (texcache-clear-dirty slot))
      ;; Non-zero look-gen recheck:
      ;; (1) Without guest-bytes-hash hook -> bails when due.
      (texcache-reset-clean slot 5)
      (multiple-value-bind (hr imgr)
          (present-tex-rt-overlay p g obase fmt-rgba 128 128 1 2 2 0 1 512 osize fmt-rgba ostride 6)
        (prt-check "vk hybrid RT overlay bails when look-gen is due without hash hook" (list hr imgr) '(0 0)))
      ;; (2) With guest-bytes-hash hook: unseeded due recheck bails; not-due hit seeds nonrt-hash;
      ;;     unchanged non-RT passes & advances clean streak; mutation bails; post-plan bailout leaves
      ;;     check-serial/nonrt-hash untouched; 100%-RT skips recheck & clears nonrt-hash.
      (let ((vk-nonrt-val #x2233445566778899)
            (vk-hash-calls 0))
        (setf (symbol-function 'present-guest-bytes-hash)
              (lambda (addr bytes)
                (declare (ignore addr bytes))
                (incf vk-hash-calls)
                vk-nonrt-val))
        (texcache-set-nonrt-hash slot 0)
        (texcache-reset-clean slot 5)
        (multiple-value-bind (hu imgu)
            (present-tex-rt-overlay p g obase fmt-rgba 128 128 1 2 2 0 1 512 osize fmt-rgba ostride 6)
          (prt-check "vk hybrid RT overlay bails on due recheck when unseeded (prev=0)" (list hu imgu) '(0 0)))
        (multiple-value-bind (hs imgs)
            (present-tex-rt-overlay p g obase fmt-rgba 128 128 1 2 2 0 1 512 osize fmt-rgba ostride 5)
          (prt-check "vk hybrid RT overlay seeds nonrt-hash on not-due hit" (list hs imgs) (list 1 oimg)))
        (multiple-value-bind (hc1 imgc1)
            (present-tex-rt-overlay p g obase fmt-rgba 128 128 1 2 2 0 1 512 osize fmt-rgba ostride 6)
          (prt-check "vk hybrid RT overlay passes non-RT rehash on due frame 1" (list hc1 imgc1) (list 1 oimg)))
        (prt-check "vk hybrid RT overlay advances clean streak (1)" (aref (tcx-clean *texcache*) slot) 1)
        (multiple-value-bind (hc2 imgc2)
            (present-tex-rt-overlay p g obase fmt-rgba 128 128 1 2 2 0 1 512 osize fmt-rgba ostride 7)
          (prt-check "vk hybrid RT overlay passes non-RT rehash on due frame 2" (list hc2 imgc2) (list 1 oimg)))
        (prt-check "vk hybrid RT overlay advances clean streak (2)" (aref (tcx-clean *texcache*) slot) 2)
        ;; Post-plan bailout (multi-layer RT refusal on due frame) must leave check-serial and nonrt-hash untouched.
        (let ((cs-before (texcache-check-serial slot))
              (nh-before (texcache-nonrt-hash slot)))
          (present-target-store p (+ obase #x00000) 128 128 fmt-rgba om0 2)
          (multiple-value-bind (hb imgb)
              (present-tex-rt-overlay p g obase fmt-rgba 128 128 1 2 2 0 1 512 osize fmt-rgba ostride 8)
            (prt-check "vk post-plan bailout refuses multi-layer RT on due frame" (list hb imgb) '(0 0)))
          (prt-check "vk post-plan bailout preserves check-serial" (texcache-check-serial slot) cs-before)
          (prt-check "vk post-plan bailout preserves nonrt-hash" (texcache-nonrt-hash slot) nh-before)
          (present-target-store p (+ obase #x00000) 128 128 fmt-rgba om0 1))
        (setq vk-nonrt-val #xAABBCCDDEEFF1122)
        (multiple-value-bind (hm2 imgm2)
            (present-tex-rt-overlay p g obase fmt-rgba 128 128 1 2 2 0 1 512 osize fmt-rgba ostride 8)
          (prt-check "vk hybrid RT overlay bails when non-RT bytes mutate" (list hm2 imgm2) '(0 0)))
        (let ((hc-before vk-hash-calls))
          (present-target-store p (+ obase ostride #x00000) 128 128 fmt-rgba 804 1)
          (present-target-store p (+ obase ostride #x10000) 64 64 fmt-rgba 805 1)
          (rtcache-record 83 804 1 (+ obase ostride #x00000) 128 128 fmt-rgba fmt-rgba 0 512 0 #x10000 0)
          (rtcache-record 84 805 1 (+ obase ostride #x10000) 64 64 fmt-rgba fmt-rgba 0 256 0 #x4000 0)
          (texcache-reset-clean slot 5)
          (multiple-value-bind (ha100 imga100)
              (present-tex-rt-overlay p g obase fmt-rgba 128 128 1 2 2 0 1 512 osize fmt-rgba ostride 99)
            (prt-check "vk 100%-RT overlay skips recheck when look-gen is due" (list ha100 imga100) (list 1 oimg)))
          (prt-check "vk 100%-RT overlay skips guest-bytes-hash completely" (- vk-hash-calls hc-before) 0)
          (prt-check "vk 100%-RT overlay clears nonrt-hash" (texcache-nonrt-hash slot) 0)
          (prt-check "vk 100%-RT overlay resets check-serial to 0" (texcache-check-serial slot) 0)
          (prt-check "vk 100%-RT overlay resets clean streak to 0" (aref (tcx-clean *texcache*) slot) 0)
          ;; Catch #2: Hybrid (clean >= 4) -> 100%-RT -> Hybrid on a NOT-DUE look-gen.
          (rtcache-clear-slot *rtcache* 83)
          (rtcache-clear-slot *rtcache* 84)
          (texcache-reset-clean slot (ash 10 32))
          (dotimes (k 4) (texcache-note-clean slot (ash 10 32)))
          (prt-check "vk Hybrid clean>=4 makes frame 11 not-due before 100%-RT"
                     (texcache-needs-recheck-p slot (ash 11 32)) 0)
          (rtcache-record 83 804 1 (+ obase ostride #x00000) 128 128 fmt-rgba fmt-rgba 0 512 0 #x10000 0)
          (rtcache-record 84 805 1 (+ obase ostride #x10000) 64 64 fmt-rgba fmt-rgba 0 256 0 #x4000 0)
          (multiple-value-bind (hnd imgnd)
              (present-tex-rt-overlay p g obase fmt-rgba 128 128 1 2 2 0 1 512 osize fmt-rgba ostride (ash 11 32))
            (prt-check "vk 100%-RT overlay hits on not-due frame 11" (list hnd imgnd) (list 1 oimg)))
          (rtcache-clear-slot *rtcache* 83)
          (rtcache-clear-slot *rtcache* 84)
          (setq vk-nonrt-val #xDEADBEEF12345678)
          (prt-check "vk Hybrid after 100%-RT immediately sees needs-recheck-p=1 on frame 11"
                     (texcache-needs-recheck-p slot (ash 11 32)) 1)
          (multiple-value-bind (hbnd imgbnd)
              (present-tex-rt-overlay p g obase fmt-rgba 128 128 1 2 2 0 1 512 osize fmt-rgba ostride (ash 11 32))
            (prt-check "vk Hybrid->100%-RT->Hybrid bails on formerly not-due frame 11" (list hbnd imgbnd) '(0 0)))
          (prt-check "vk Hybrid->100%-RT->Hybrid bail leaves nonrt-hash at 0" (texcache-nonrt-hash slot) 0)
          (setq vk-nonrt-val #xAABBCCDDEEFF1122))
        ;; Real-world lifecycle: full upload -> texcache-seed-nonrt-hash -> next frame (gen+1, DUE!) HITS!
        (texcache-uploaded slot)
        (texcache-clear-dirty slot)
        (texcache-reset-clean slot 10)
        (prt-check "vk texcache-seed-nonrt-hash seeds after full upload"
                   (/= (texcache-seed-nonrt-hash slot obase fmt-rgba 128 128 2 2 ostride osize
                                                 *gfx-rt-mip-offs* (gfx-rt-mip-offs-count)) 0) t)
        (multiple-value-bind (hu2 imgu2)
            (present-tex-rt-overlay p g obase fmt-rgba 128 128 1 2 2 0 1 512 osize fmt-rgba ostride 11)
          (prt-check "vk hybrid RT overlay hits on next frame (DUE gen+1) after upload seed"
                     (list hu2 imgu2) (list 1 oimg)))
        (prt-check "vk hybrid RT overlay advances clean streak after upload-seeded DUE hit"
                   (aref (tcx-clean *texcache*) slot) 1)
        (setf (symbol-function 'present-guest-bytes-hash)
              (lambda (addr bytes) (declare (ignore addr bytes)) 0)))
      (texcache-wrote (+ obase ostride) #x1000)
      (multiple-value-bind (hw imgw)
          (present-tex-rt-overlay p g obase fmt-rgba 128 128 1 2 2 0 1 512 osize fmt-rgba ostride 0)
        (prt-check "vk hybrid RT overlay bails on texcache-wrote empty dirty" (list hw imgw) '(0 0)))
      (texcache-uploaded slot)
      (texcache-clear-dirty slot)
      ;; Attached non-layer-0 RT sets *texcache-rt-ov-attached* and keeps rt-gen 0.
      (present-target-store p (+ obase ostride) 128 128 fmt-rgba 803 1)
      (rtcache-record 82 803 1 (+ obase ostride) 128 128 fmt-rgba fmt-rgba 0 512 0 #x10000 0)
      (setf (gfx-ref g color-target count) 1
            (gfx-ref g attachment 0 address) (+ obase ostride)
            (gfx-ref g color-target 0 format) fmt-rgba)
      (multiple-value-bind (ha imga)
          (present-tex-rt-overlay p g obase fmt-rgba 128 128 1 2 2 0 1 512 osize fmt-rgba ostride 0)
        (prt-check "vk hybrid RT overlay hits with attached layer 1 RT" (list ha imga) (list 1 oimg)))
      (prt-check "vk hybrid RT overlay flags attached non-layer-0 RT" *texcache-rt-ov-attached* 1)
      (prt-check "vk hybrid RT overlay leaves rt-gen 0 when attached" (texcache-rt-gen slot) 0)
      (setf (gfx-ref g color-target count) 0
            (gfx-ref g attachment 0 address) 0
            (gfx-ref g color-target 0 format) 0)
      (rtcache-clear-slot *rtcache* 82)
      ;; Interior overlapping RT not at a (layer, level) boundary:
      ;; clean unattached interior RT in non-RT Layer 1 is allowed; dirty, color-attached,
      ;; depth-attached (active-depth-only = nil), or matched-RT-overlapping interior RTs must bail.
      (let ((int-l1 (+ obase ostride #x1000))
            (int-l0 (+ obase #x1000)))
        (present-target-store p int-l1 32 32 fmt-rgba 806 1)
        (rtcache-record 85 806 1 int-l1 32 32 fmt-rgba fmt-rgba 0 128 0 #x1000 0)
        (multiple-value-bind (hic imgic)
            (present-tex-rt-overlay p g obase fmt-rgba 128 128 1 2 2 0 1 512 osize fmt-rgba ostride 0)
          (prt-check "vk hybrid RT overlay allows clean unattached interior RT in non-RT layer 1"
                     (list hic imgic) (list 1 oimg)))
        (rtcache-mark-dirty 806)
        (multiple-value-bind (hid imgid)
            (present-tex-rt-overlay p g obase fmt-rgba 128 128 1 2 2 0 1 512 osize fmt-rgba ostride 0)
          (prt-check "vk hybrid RT overlay refuses dirty interior RT in layer 1" (list hid imgid) '(0 0)))
        (rtcache-record 85 806 1 int-l1 32 32 fmt-rgba fmt-rgba 0 128 0 #x1000 0)
        (setf (gfx-ref g color-target count) 1
              (gfx-ref g attachment 0 address) int-l1
              (gfx-ref g color-target 0 format) fmt-rgba)
        (multiple-value-bind (hia imgia)
            (present-tex-rt-overlay p g obase fmt-rgba 128 128 1 2 2 0 1 512 osize fmt-rgba ostride 0)
          (prt-check "vk hybrid RT overlay refuses color-attached interior RT" (list hia imgia) '(0 0)))
        (setf (gfx-ref g color-target count) 0
              (gfx-ref g attachment 0 address) 0
              (gfx-ref g color-target 0 format) 0
              (gfx-ref g depth-attachment address) int-l1
              (gfx-ref g depth-target format) fmt-rgba
              (gfx-ref g depth test) 0
              (gfx-ref g depth write) 0
              (gfx-ref g stencil test) 0)
        (multiple-value-bind (hidp imgidp)
            (present-tex-rt-overlay p g obase fmt-rgba 128 128 1 2 2 0 1 512 osize fmt-rgba ostride 0)
          (prt-check "vk hybrid RT overlay refuses depth-attached interior RT (inactive depth)"
                     (list hidp imgidp) '(0 0)))
        (setf (gfx-ref g depth-attachment address) 0
              (gfx-ref g depth-target format) 0)
        ;; Interior RT overlapping matched RT om0 must refuse even when clean (incl. after writeback),
        ;; and must preserve tcx-dirty-lo/hi without clearing it.
        (present-target-store p int-l0 32 32 fmt-rgba 807 1)
        (rtcache-record 85 807 1 int-l0 32 32 fmt-rgba fmt-rgba 0 128 0 #x1000 0)
        (rtcache-mark-dirty 807)
        (rtcache-finish-writeback 85 int-l0 nil)
        (texcache-mark-dirty slot int-l0 (+ int-l0 #x1000))
        (multiple-value-bind (hio imgio)
            (present-tex-rt-overlay p g obase fmt-rgba 128 128 1 2 2 0 1 512 osize fmt-rgba ostride 0)
          (prt-check "vk hybrid RT overlay refuses interior RT overlapping matched RT om0" (list hio imgio) '(0 0)))
        (prt-check "vk hybrid RT overlay refusal preserves tcx-dirty-lo/hi"
                   (list (aref (tcx-dirty-lo *texcache*) slot) (aref (tcx-dirty-hi *texcache*) slot))
                   (list int-l0 (+ int-l0 #x1000)))
        (texcache-clear-dirty slot)
        (rtcache-clear-slot *rtcache* 85))
      ;; Multi-layer Vulkan RT (layers > 1) must be refused cleanly.
      (present-target-store p (+ obase #x00000) 128 128 fmt-rgba om0 2)
      (multiple-value-bind (hm imgm)
          (present-tex-rt-overlay p g obase fmt-rgba 128 128 1 2 2 0 1 512 osize fmt-rgba ostride 0)
        (prt-check "vk hybrid RT overlay refuses multi-layer RT" (list hm imgm) '(0 0))))

    ;; 6. Deterministic probe-step bound for rtcache-write-gen lookups across the whole run.
    (prt-check-le "rtcache probe steps bounded" (rtc-probe-steps *rtcache*) 3000)
    (format t "perf: rt_lookup full_hits=1000 crop_refreshes=2/251 slice_copies=8/251 end_passes=2 probe_steps=~D~%"
            (rtc-probe-steps *rtcache*))
    (when (> *prt-fail* 0)
      (error "perf_rt_lookup: ~D failure(s)" *prt-fail*))))

(prt-main)
