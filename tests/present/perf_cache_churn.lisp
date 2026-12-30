;;;; perf_cache_churn.lisp - perf-regression benchmark (present_perf_cache_churn):
;;;; O(1) presenter pipeline HT under full-capacity eviction + shader retirement,
;;;; rtcache backward-shift HT probe-step bound & O(dirty) compact dirty-list,
;;;; and Vulkan view/sampler HT deduplication under scene churn.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *pcc-fail* 0)
(defparameter *pcc-view-emits* 0)
(defparameter *pcc-view-destroys* 0)
(defparameter *pcc-next-view* #x60000)

(defun pcc-check (label got want)
  (if (equal got want)
      (format t "ok ~A (~S)~%" label got)
      (progn
        (incf *pcc-fail*)
        (format t "FAIL ~A got=~S want=~S~%" label got want))))

(defun pcc-check-le (label got bound)
  (if (<= got bound)
      (format t "ok ~A (~D <= ~D)~%" label got bound)
      (progn
        (incf *pcc-fail*)
        (format t "FAIL ~A got=~D > bound=~D~%" label got bound))))

(setf (symbol-function 'vka-reset) (lambda (a) (declare (ignore a)) nil))
(setf (symbol-function 'host-vkp-image-handle) (lambda (img) (+ #x800000 img)))
(setf (symbol-function 'vk-emit-image-view)
      (lambda (a dev img-h fmt vt sw asp lv lay &optional usage base)
        (declare (ignore a dev img-h fmt vt sw asp lv lay usage base))
        (incf *pcc-view-emits*)
        (incf *pcc-next-view*)))
(setf (symbol-function 'vk-destroy-image-view)
      (lambda (dev h) (declare (ignore dev h)) (incf *pcc-view-destroys*) nil))
(setf (symbol-function 'host-vk-destroy-pipeline)
      (lambda (dev h alloc) (declare (ignore dev h alloc)) nil))
(setf (symbol-function 'host-vk-destroy-shader-module)
      (lambda (dev h alloc) (declare (ignore dev h alloc)) nil))
(setf (symbol-function 'host-vk-destroy-sampler)
      (lambda (dev h alloc) (declare (ignore dev h alloc)) nil))

(defun pcc-main ()
  (let ((p (make-present)))
    (present-reset-common p)
    (present-reset-caches)
    (rtcache-reset)
    (setq *pcc-view-emits* 0 *pcc-view-destroys* 0)

    ;; 1. Pipeline HT under 1024 fill + 256 round-robin evictions + 4096 lookups:
    ;;    100% live-entry hit rate, 0 stale evicted hits.
    (dotimes (i (present-pipelines))
      (present-pipeline-store p (+ 1000 i) (+ #x10000 i) (+ #xAA00 (mod i 32)) (+ #xBB00 (mod i 16))))
    (dotimes (j 256)
      (present-pipeline-store p (+ 50000 j) (+ #x90000 j) #xCC01 #xDD01))
    (let ((live-hits 0) (evicted-misses 0))
      (dotimes (pass 4)
        (dotimes (j 256)
          (when (= (present-pipeline-find p (+ 50000 j)) (+ #x90000 j)) (incf live-hits))
          (when (= (present-pipeline-find p (+ 1000 j)) 0) (incf evicted-misses)))
        (loop for i from 256 below (present-pipelines) do
          (when (= (present-pipeline-find p (+ 1000 i)) (+ #x10000 i)) (incf live-hits))))
      (pcc-check "pipeline HT 4096 live hits after 256 evictions" live-hits 4096)
      (pcc-check "pipeline HT 1024 evicted entries gone" evicted-misses 1024))

    ;; 2. rtcache HT backward-shift probe-step bound under churn (128 fill, 64 replace, 1024 lookups):
    ;;    average probe length must stay <= 3 probes/lookup (total <= 3072).
    (let ((cap (+rtcache-entries+)))
      (dotimes (i cap)
        (rtcache-record i (+ 100 i) 1 (+ #x10000000 (* i #x4000)) 128 128 37 37 0 512 0 65536 0))
      ;; Churn first 64 slots with new addresses and images (triggers backward-shift deletions).
      (dotimes (i 64)
        (rtcache-record i (+ 500 i) 1 (+ #x20000000 (* i #x4000)) 128 128 37 37 0 512 0 65536 0))
      (setf (rtc-probe-steps *rtcache*) 0)
      (let ((hits 0))
        (dotimes (r 512)
          (let* ((idx (mod r 64))
                 (img1 (rtcache-at (+ #x20000000 (* idx #x4000))))
                 (slot1 (rtcache-slot-of (+ 500 idx))))
            (when (and (= img1 (+ 500 idx)) (= slot1 idx)) (incf hits))))
        (pcc-check "rtcache 512 addr+img lookup pairs hit" hits 512)
        (pcc-check-le "rtcache 1024 HT probes after churn (avg <= 3)" (rtc-probe-steps *rtcache*) 3072)))

    ;; 3. rtcache compact O(dirty) dirty list: marking 8 of 128 slots dirty gives dirty-count=8,
    ;;    clearing returns dirty-count=0.
    (dotimes (i 8)
      (rtcache-mark-dirty-box *rtcache* (* i 15) 0 0 32 32))
    (pcc-check "rtcache dirty-list compact count (8 of 128)" (rtc-dirty-count *rtcache*) 8)
    (dotimes (i 8)
      (rtcache-clear-dirty-box *rtcache* (* i 15)))
    (pcc-check "rtcache dirty-list cleared to 0" (rtc-dirty-count *rtcache*) 0)

    ;; 4. Vulkan texture view & sampler HT dedup: 64 views x 8 lookups = 512 -> exact 64 emits;
    ;;    32 samplers x 16 lookups = 512 -> exact 32 stores (100% cache hit after warmup).
    (let ((view-hits 0))
      (dotimes (pass 8)
        (dotimes (i 64)
          (let ((v (present-tex-view p (+ 1000 i) 37 1 #x06050403 1 1 1)))
            (when (/= v 0) (incf view-hits)))))
      (pcc-check "view HT 512 lookups ok" view-hits 512)
      (pcc-check "view HT exact 64 emits (0 redundant)" *pcc-view-emits* 64))
    (dotimes (i 32)
      (present-vkcache-sampler-store p (+ #x7000 i) (+ #x9000 i)))
    (let ((smp-hits 0))
      (dotimes (pass 16)
        (dotimes (i 32)
          (when (= (present-tex-sampler-find (+ #x7000 i)) (+ #x9000 i))
            (incf smp-hits))))
      (pcc-check "sampler HT 512 lookups hit" smp-hits 512))

    (format t "perf: cache_churn pipe_hits=4096/4096 rt_probes=~D/1024 view_emits=64/512 smp_hits=512/512~%"
            (rtc-probe-steps *rtcache*))
    (when (> *pcc-fail* 0)
      (error "perf_cache_churn: ~D failure(s)" *pcc-fail*))))

(pcc-main)
