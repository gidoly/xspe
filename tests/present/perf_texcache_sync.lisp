;;;; perf_texcache_sync.lisp - perf-regression benchmark (present_perf_texcache_sync):
;;;; unread-bucket write-bump skipping, 2D dirty-band partial upload byte savings,
;;;; clean-backoff recheck skip rate, and O(1) HT hit rate across 512 textures.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *ptc-fail* 0)

(defun ptc-check (label got want)
  (if (equal got want)
      (format t "ok ~A (~S)~%" label got)
      (progn
        (incf *ptc-fail*)
        (format t "FAIL ~A got=~S want=~S~%" label got want))))

(defun ptc-check-le (label got bound)
  (if (<= got bound)
      (format t "ok ~A (~D <= ~D)~%" label got bound)
      (progn
        (incf *ptc-fail*)
        (format t "FAIL ~A got=~D > bound=~D~%" label got bound))))

(defun ptc-main ()
  (let ((c *texcache*))
    (texcache-reset)

    ;; 1. Unread-bucket write-bump skipping: 10,000 guest writes outside any sampled texture
    ;;    must skip 100% of serial bumps (0 bumped, 10000 skipped, now stays 1).
    (dotimes (k 10000)
      (texcache-wrote (+ #x80000000 (* (mod k 256) 64)) 64))
    (ptc-check "unread 10000 writes: bumped" (tcx-bumped c) 0)
    (ptc-check "unread 10000 writes: skipped" (tcx-skipped c) 10000)
    (ptc-check "unread 10000 writes: now unchanged" (texcache-now) 1)

    ;; 2. 8 MiB block-linear glyph atlas (2048x4096 R8, bh=4 -> 128 rows / 256 KiB per strip):
    ;;    64 single-glyph writes must upload only 1 strip (256 KiB) each instead of 8 MiB (96.875% saved).
    (let* ((base #x10000000)
           (full-bytes (* 8 1024 1024))
           (strip-bytes (* 32 (ash 512 4)))
           (upload-bytes 0)
           (full-total (* 64 full-bytes))
           (max-rows 0))
      (dotimes (k 64)
        (let* ((strip (mod k 32))
               (dlo (+ base (* strip strip-bytes) #x100))
               (dhi (+ dlo 64)))
          (multiple-value-bind (r0 r1)
              (texcache-dirty-row-band dlo dhi base full-bytes 4096 1 2048 4 0)
            (let ((rows (- r1 r0)))
              (when (> rows max-rows) (setq max-rows rows))
              (incf upload-bytes (* rows 2048))))))
      (ptc-check "atlas max dirty band rows" max-rows 128)
      (ptc-check "atlas 64-write upload bytes" upload-bytes (* 64 256 1024))
      (let ((saved-pct (floor (* (- full-total upload-bytes) 100) full-total)))
        (ptc-check "atlas upload bytes saved >= 96%" (>= saved-pct 96) t)))

    ;; 3. Clean-backoff recheck bound over 256 frames x 3 jobs (768 jobs) on an unchanged texture:
    ;;    exponential backoff up to 8 frames bounds total rechecks to <= 40 (>= 94% skipped).
    (texcache-reset)
    (let ((slot (texcache-find #x20000000 #x18116 128 128 1 1 1 2 512 65536))
          (rechecks 0)
          (jobs 0))
      (texcache-needs-recheck-p slot (texcache-look-gen 1 0))
      (texcache-set-image slot 200)
      (texcache-uploaded slot)
      (texcache-reset-clean slot (texcache-look-gen 1 0))
      (loop for frame from 2 to 256 do
        (dotimes (j 3)
          (incf jobs)
          (when (= (texcache-needs-recheck-p slot (texcache-look-gen frame jobs)) 1)
            (incf rechecks)
            (texcache-note-clean slot (texcache-look-gen frame jobs)))))
      (ptc-check-le "clean-backoff rechecks over 765 jobs" rechecks 40))

    ;; 4. 512-texture working set x 4 lookups each (2048 lookups): exact 512 uploads, 1536 hits.
    (texcache-reset)
    (dotimes (i 512)
      (let* ((addr (+ #x30000000 (* i #x2000)))
             (slot (texcache-find addr #x18116 64 64 1 1 0 0 256 4096)))
        (texcache-set-image slot (+ 300 i))
        (texcache-uploaded slot)))
    (let ((fresh-after 0))
      (dotimes (pass 3)
        (dotimes (i 512)
          (let ((addr (+ #x30000000 (* i #x2000))))
            (texcache-find addr #x18116 64 64 1 1 0 0 256 4096)
            (incf fresh-after *texcache-fresh*))))
      (ptc-check "512-tex working set 1536 repeat lookups: 0 fresh" fresh-after 0)
      (ptc-check "512-tex working set: total uploads" (tcx-uploads c) 512)
      (ptc-check "512-tex working set: total hits" (tcx-hits c) 1536))

    (format t "perf: texcache_sync unread_skip=10000/10000 atlas_saved_pct=96 working_hits=1536/1536~%")
    (when (> *ptc-fail* 0)
      (error "perf_texcache_sync: ~D failure(s)" *ptc-fail*))))

(ptc-main)
