;;;; bufcache_draw.lisp - unit tests for staged-buffer cache, cbuf dedup/continuation cache, and dynamic-state bitmask.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *test-put-calls* 0)
(defparameter *test-gcn-binds* 0)
(defparameter *test-last-gcn* 0)

(defun present-guest-put (at address bytes)
  (declare (type u32 at bytes) (type u64 address) (ignorable at))
  (setq *test-put-calls* (+ *test-put-calls* 1))
  (if (and (/= address 0) (> bytes 0)) 1 0))

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun bufcache-draw-main ()
  (let ((p *present*) (a *present-arena*) (g (make-gfx)))
    (present-open 64 64 0)
    (present-frame p)
    (present-reset-caches)

    ;; 1. Staged-buffer cache: hit, reuse of exact upload offset, and zero extra guest copies
    (setq *test-put-calls* 0 *present-input-hits* 0)
    (setf (pbc-hits *present-bufcache*) 0
          (pbc-misses *present-bufcache*) 0
          (pbc-invalidated *present-bufcache*) 0)
    (let* ((at1 (present-stage p #x100000 512))
           (up1 (pr-upload p))
           (at2 (present-stage p #x100000 512))
           (up2 (pr-upload p)))
      (check "stage miss allocates" (not (= at1 #xFFFFFFFF)) t)
      (check "stage hit returns identical offset" at2 at1)
      (check "stage hit does not advance upload cursor" up2 up1)
      (check "stage hit skips guest copy" *test-put-calls* 1)
      (check "stage hit counter incremented" *present-input-hits* 1)
      (check "bufcache active count" (pbc-active *present-bufcache*) 1))

    ;; 2. Surgical dirty-range invalidation: non-overlapping keeps cache hot, overlapping invalidates
    (let ((at-b (present-stage p #x200000 1024)))
      (check "second buffer staged" (not (= at-b #xFFFFFFFF)) t)
      (check "two active entries" (pbc-active *present-bufcache*) 2)
      ;; Non-overlapping write
      (present-stage-invalidate-range #x300000 4096)
      (check "non-overlapping write keeps both active" (pbc-active *present-bufcache*) 2)
      ;; High-address overflow-safe range check
      (present-stage-invalidate-range #xFFFFFFFFFFFFF000 #x2000)
      (check "high-address clamp keeps low entries" (pbc-active *present-bufcache*) 2)
      ;; Overlapping write on first buffer [#x100000, #x100200)
      (present-stage-invalidate-range #x100100 64)
      (check "overlapping write invalidates only first entry" (pbc-active *present-bufcache*) 1)
      (check "invalidated counter incremented" (pbc-invalidated *present-bufcache*) 1)
      ;; Second buffer still hits, first buffer misses and re-stages
      (let ((puts-before *test-put-calls*))
        (check "unaffected second buffer still hits" (present-stage p #x200000 1024) at-b)
        (check "second buffer hit did zero copies" *test-put-calls* puts-before)
        (let ((at1-new (present-stage p #x100000 512)))
          (check "invalidated first buffer re-staged" (not (= at1-new #xFFFFFFFF)) t)
          (check "invalidated first buffer copied once" *test-put-calls* (+ puts-before 1)))))

    ;; 3. Upload epoch bump invalidates all cached entries
    (let ((puts-before *test-put-calls*))
      (setf (pr-uploads p) (+ (pr-uploads p) 1))
      (let ((at-ep (present-stage p #x200000 1024)))
        (check "upload epoch change triggers re-stage" (not (= at-ep #xFFFFFFFF)) t)
        (check "upload epoch change copied once" *test-put-calls* (+ puts-before 1))))

    ;; 4. present-stage-vertices reuses exact (buffer, offset) across consecutive draws
    (setf (gfx-ref g vertex-binding count) 2
          (gfx-ref g vertex-buffer 0 address) #x400000
          (gfx-ref g vertex-buffer 0 size) 256
          (gfx-ref g vertex-buffer 1 address) #x401000
          (gfx-ref g vertex-buffer 1 size) 512)
    (let ((puts-before *test-put-calls*))
      (check "stage-vertices draw 1" (present-stage-vertices p g) 2)
      (let ((b0 (gfx-ref g vertex-buffer 0 buffer))
            (o0 (gfx-ref g vertex-buffer 0 offset))
            (b1 (gfx-ref g vertex-buffer 1 buffer))
            (o1 (gfx-ref g vertex-buffer 1 offset)))
        (check "stage-vertices draw 1 copied 2" *test-put-calls* (+ puts-before 2))
        (check "stage-vertices draw 2" (present-stage-vertices p g) 2)
        (check "stage-vertices draw 2 copied 0" *test-put-calls* (+ puts-before 2))
        (check "stage-vertices vb0 buffer eq" (gfx-ref g vertex-buffer 0 buffer) b0)
        (check "stage-vertices vb0 offset eq" (gfx-ref g vertex-buffer 0 offset) o0)
        (check "stage-vertices vb1 buffer eq" (gfx-ref g vertex-buffer 1 buffer) b1)
        (check "stage-vertices vb1 offset eq" (gfx-ref g vertex-buffer 1 offset) o1)))
    ;; With enabled vertex attribute referencing only binding 0, binding 1 is skipped
    (present-stage-invalidate)
    (setf (gfx-ref g vertex-attribute 0 enable) 1
          (gfx-ref g vertex-attribute 0 binding) 0)
    (let ((puts-before *test-put-calls*))
      (check "stage-vertices skips unused binding 1" (present-stage-vertices p g) 1)
      (check "stage-vertices copied only binding 0" *test-put-calls* (+ puts-before 1)))
    (setf (gfx-ref g vertex-attribute 0 enable) 0)

    ;; 5. Constant-bank intra-draw dedup (shared VS/FS bank) and cross-draw continuation cache
    (present-cbuf-invalidate)
    (setf (pcb-hits *present-cbufcache*) 0
          (pcb-misses *present-cbufcache*) 0
          (pcb-dedups *present-cbufcache*) 0
          (pcb-invalidated *present-cbufcache*) 0
          ;; Group 0 bank 0 (VS) and Group 4 bank 0 (FS) share the same UBO at #x500000 (256 bytes)
          (gfx-ref g constant-buffer 0 address) #x500000
          (gfx-ref g constant-buffer 0 size) 256
          (gfx-ref g constant-buffer 1 address) #x501000
          (gfx-ref g constant-buffer 1 size) 128
          (gfx-ref g constant-buffer 72 address) #x500000
          (gfx-ref g constant-buffer 72 size) 256)
    (let ((puts-before *test-put-calls*))
      (multiple-value-bind (ok1 at1)
          (present-stage-cbufs p g #x10000000000 #x10000 3 1 0 0 0)
        (check "cbuf draw 1 ok" ok1 1)
        (check "cbuf intra-draw dedup saved 1 copy" *test-put-calls* (+ puts-before 2))
        (check "cbuf dedup counter" (pcb-dedups *present-cbufcache*) 1)
        ;; Second draw with identical banks hits continuation cache (0 copies, same offset)
        (let ((up-before (pr-upload p)))
          (multiple-value-bind (ok2 at2)
              (present-stage-cbufs p g #x10000000000 #x10000 3 1 0 0 0)
            (check "cbuf draw 2 ok" ok2 1)
            (check "cbuf draw 2 reuses offset" at2 at1)
            (check "cbuf draw 2 zero upload growth" (pr-upload p) up-before)
            (check "cbuf draw 2 zero guest copies" *test-put-calls* (+ puts-before 2))
            (check "cbuf continuation hit counter" (pcb-hits *present-cbufcache*) 1)))
        ;; Non-overlapping write preserves continuation cache
        (present-cbuf-invalidate-range #x600000 4096)
        (check "cbuf non-overlapping write keeps valid" (pcb-valid *present-cbufcache*) 1)
        ;; Overlapping write on bank #x501000 invalidates continuation cache
        (present-cbuf-invalidate-range #x501000 16)
        (check "cbuf overlapping write invalidates" (pcb-valid *present-cbufcache*) 0)
        (check "cbuf invalidated counter" (pcb-invalidated *present-cbufcache*) 1)
        (multiple-value-bind (ok3 at3)
            (present-stage-cbufs p g #x10000000000 #x10000 3 1 0 0 0)
          (check "cbuf draw 3 ok after invalidate" ok3 1)
          (check "cbuf draw 3 allocated fresh offset" (not (= at3 at1)) t)
          (check "cbuf draw 3 re-copied only invalidated bank" *test-put-calls* (+ puts-before 3)))))

    ;; 6. Dynamic-state dirty bitmask skipping
    (present-cb-invalidate p)
    (setf (pr-dyn-draws p) 0 (pr-dyn-emitted p) 0 (pr-dyn-skipped p) 0)
    (let ((cb (pr-cb p)))
      (check "dyn first draw emits all 6 groups"
             (present-emit-dynamic-state p a cb 0.0 0.0 64.0 64.0 0.0 1.0 0 0 64 64
                                         1 1 3 1 0 0 0 1 0.0 0.0 0.0 1.0)
             +present-dyn-all+)
      (check "dyn identical draw emits 0 groups"
             (present-emit-dynamic-state p a cb 0.0 0.0 64.0 64.0 0.0 1.0 0 0 64 64
                                         1 1 3 1 0 0 0 1 0.0 0.0 0.0 1.0)
             0)
      (check "dyn scissor-only change emits +present-dyn-sc+"
             (present-emit-dynamic-state p a cb 0.0 0.0 64.0 64.0 0.0 1.0 4 4 32 32
                                         1 1 3 1 0 0 0 1 0.0 0.0 0.0 1.0)
             +present-dyn-sc+)
      (check "dyn blend-only change emits +present-dyn-blend+"
             (present-emit-dynamic-state p a cb 0.0 0.0 64.0 64.0 0.0 1.0 4 4 32 32
                                         1 1 3 1 0 0 0 1 1.0 0.5 0.25 1.0)
             +present-dyn-blend+)
      (check "dyn depth+raster change emits depth|raster"
             (present-emit-dynamic-state p a cb 0.0 0.0 64.0 64.0 0.0 1.0 4 4 32 32
                                         0 0 7 2 1 0 0 1 1.0 0.5 0.25 1.0)
             (logior +present-dyn-depth+ +present-dyn-raster+))
      (check "dyn total draws" (pr-dyn-draws p) 5)
      (check "dyn total emitted groups" (pr-dyn-emitted p) 10)
      (check "dyn total skipped groups" (pr-dyn-skipped p) 20)
      (present-cb-invalidate p)
      (check "dyn after cb-invalidate emits all 6 groups"
             (present-emit-dynamic-state p a cb 0.0 0.0 64.0 64.0 0.0 1.0 4 4 32 32
                                         0 0 7 2 1 0 0 1 1.0 0.5 0.25 1.0)
             +present-dyn-all+))

    ;; 7. present-reserve-upload: detile accounts only CPU source bytes (bytes-a), not GPU output scratch (bytes-b)
    (let ((en-sym (and (find-package :lib) (find-symbol "*PROF-ENABLED*" :lib)))
          (bytes-sym (and (find-package :lib) (find-symbol "*PROF-UPLOAD-BYTES*" :lib)))
          (ups-sym (and (find-package :lib) (find-symbol "*PROF-UPLOADS*" :lib))))
      (when (and en-sym bytes-sym ups-sym)
        (let ((saved-en (symbol-value en-sym))
              (saved-bytes (symbol-value bytes-sym))
              (saved-ups (symbol-value ups-sym)))
          (setf (symbol-value en-sym) 1
                (symbol-value bytes-sym) 0
                (symbol-value ups-sym) 0)
          (let ((at-det (present-reserve-upload p 0 1 1024 4096 0))
                (at-lin (present-reserve-upload p 0 0 512 2048 0)))
            (check "reserve-upload detile allocates" (not (= at-det #xFFFFFFFF)) t)
            (check "reserve-upload linear allocates" (not (= at-lin #xFFFFFFFF)) t)
            (check "reserve-upload accounts bytes-a only" (symbol-value bytes-sym) 1536)
            (check "reserve-upload count" (symbol-value ups-sym) 2))
          (setf (symbol-value en-sym) saved-en
                (symbol-value bytes-sym) saved-bytes
                (symbol-value ups-sym) saved-ups))))

    ;; 8. present-refresh-crop (GPU-to-GPU copy, zero waits), sRGB/UNORM + mip RT lookup, and SSBO window cbuf cache
    (let ((copies nil) (reads 0) (waits 0)
          (orig-copy (symbol-function 'host-vkp-image-copy))
          (orig-read (symbol-function 'host-vkp-read-image))
          (orig-wait (symbol-function 'host-vkp-wait)))
      (unwind-protect
           (progn
             (setf (symbol-function 'host-vkp-image-copy)
                   (lambda (src dst w h) (push (list src dst w h) copies) 1)
                   (symbol-function 'host-vkp-read-image)
                   (lambda (img w h off tb) (declare (ignore img w h off tb)) (incf reads) 0)
                   (symbol-function 'host-vkp-wait)
                   (lambda () (incf waits) nil))
             (check "refresh-crop returns crop image" (present-refresh-crop p 7 12 640 360 4) 12)
             (check "refresh-crop uses GPU image-copy" copies '((7 12 640 360)))
             (check "refresh-crop zero CPU readbacks" reads 0)
             (check "refresh-crop zero GPU waits" waits 0))
        (setf (symbol-function 'host-vkp-image-copy) orig-copy
              (symbol-function 'host-vkp-read-image) orig-read
              (symbol-function 'host-vkp-wait) orig-wait)))
    (let ((srgb-fmt (vk-value VK_FORMAT_R8G8B8A8_SRGB))
          (unorm-fmt (vk-value VK_FORMAT_R8G8B8A8_UNORM))
          (orig-sfmt (symbol-function 'present-surface-vk-format)))
      (unwind-protect
           (progn
             (setf (symbol-function 'present-surface-vk-format)
                   (lambda (code) (cond ((= code 1) srgb-fmt) ((= code 2) unorm-fmt) (t 0)))
                   (pr-target-count p) 2
                   (aref (pr-target-address p) 0) #x100000 (aref (pr-target-image p) 0) 21
                   (aref (pr-target-width p) 0) 1280 (aref (pr-target-height p) 0) 720
                   (aref (pr-target-layers p) 0) 1 (aref (pr-target-format p) 0) 1
                   (aref (pr-target-address p) 1) #x200000 (aref (pr-target-image p) 1) 22
                   (aref (pr-target-width p) 1) 1280 (aref (pr-target-height p) 1) 720
                   (aref (pr-target-layers p) 1) 1 (aref (pr-target-format p) 1) 2)
             (multiple-value-bind (hit img)
                 (present-tex-rt-lookup p g #x100000 (gfx-code texture-kind d2) 1280 720 1 1 1 unorm-fmt 4 0 0)
               (check "sRGB RT hit by UNORM sample" (list hit img) '(1 21)))
             (multiple-value-bind (hit img)
                 (present-tex-rt-lookup p g #x100000 (gfx-code texture-kind d2) 1280 720 1 1 4 unorm-fmt 4 0 0)
               (check "sRGB RT hit with eff-levels=4" (list hit img) '(1 21)))
             (multiple-value-bind (hit img)
                 (present-tex-rt-lookup p g #x200000 (gfx-code texture-kind d2) 1280 720 1 1 2 srgb-fmt 4 0 0)
               (check "UNORM RT hit by sRGB sample" (list hit img) '(1 22))))
        (setf (symbol-function 'present-surface-vk-format) orig-sfmt)))
    (present-cbuf-invalidate)
    (present-win-reset)
    (present-win-add #x300000 256)
    (setf (pr-upload p) 0 (pcb-hits *present-cbufcache*) 0 (pcb-misses *present-cbufcache*) 0)
    (multiple-value-bind (ok1 at1) (present-stage-cbufs p g #x1000000 #x10000 0 0 0 0 1)
      (check "stage-cbufs win-used miss succeeds" ok1 1)
      (multiple-value-bind (ok2 at2) (present-stage-cbufs p g #x1000000 #x10000 0 0 0 0 1)
        (check "stage-cbufs win-used second call hits cache" (list ok2 (= at1 at2) (pcb-hits *present-cbufcache*)) '(1 t 1)))
      (present-cbuf-invalidate-range #x300080 16)
      (check "cbuf-invalidate-range clears cached SSBO window" (pcb-valid *present-cbufcache*) 0))

    ;; 9. Inline FNV-1a mix step & division-free upload chunk fast path
    (check "present-mix-step matches gfx-mix"
           (present-mix-step #xCBF29CE484222325 #x123456789ABCDEF0)
           (gfx-mix #xCBF29CE484222325 #x123456789ABCDEF0))
    (setf (pr-upload-chunk p) 4096
          (aref (pr-upload-buffers p) 0) #xA000
          (aref (pr-upload-buffers p) 1) #xB000)
    (check "upload-buffer-of fast path (< chunk)" (present-upload-buffer-of p 256) #xA000)
    (check "upload-local fast path (< chunk)" (present-upload-local p 256) 256)
    (check "upload-buffer-of chunk 1 (>= chunk)" (present-upload-buffer-of p 4352) #xB000)
    (check "upload-local chunk 1 (>= chunk)" (present-upload-local p 4352) 256)
    (dotimes (i 16) (setf (gfx-ref g vertex-attribute i enable) 0))
    (check "validate-verts sets repack-any=0 when no attr enabled"
           (list (present-draw-validate-verts g) *present-draw-attr-mask* *present-draw-repack-any*)
           '(0 0 0))
    (check "ieee-add f32 rne fast path exact"
           (core:fadd :f32 :rne #x3FC00000 #x40200000) #x40800000)
    (check "ieee-fma f32 rne fast path exact"
           (core:ffma :f32 :rne #x40000000 #x40400000 #x3F800000) #x40E00000)

    (format t "bufcache_draw tests passed~%")))

(bufcache-draw-main)
