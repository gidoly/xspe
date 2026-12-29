;;;; gpu_blit_offload.lisp - Verify core:gfx COPY-IMAGE + Maxwell 2D GPU-to-GPU blit offload & guardrails (VK + DX12).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(defvar *t-fail* 0)
(defvar *t-before-reads* 0)

(defun t-check (name got want)
  (unless (equal got want)
    (setq *t-fail* (+ *t-fail* 1))
    (format t "FAIL ~A: got ~S want ~S~%" name got want)))

(defun t-w32 (gva val)
  (let ((pa (gmmu-translate gva)))
    (when (/= pa 0) (core:wmem-write 32 pa val))))

(defun t-r32 (gva)
  (let ((pa (gmmu-translate gva)))
    (if (/= pa 0) (core:wmem-read 32 pa) 0)))

;; Ensure GPU blit offload hook is active when running standalone against present(VK/DX12) + gpuwb.
(define-mx-try-gpu-blit)

;; Wrap mx-before-read to count CPU readback stalls triggered by mx-blit.
(let ((orig-br #'mx-before-read))
  (setf (symbol-function 'mx-before-read)
        (lambda (gva bytes)
          (setq *t-before-reads* (+ *t-before-reads* 1))
          (funcall orig-br gva bytes))))

(defun t-setup-2d-blit (ch sbase dbase sfmt dfmt sp dp sbh dbh spitch dpitch sw sh dsw dsh
                        dx dy dw dh sx sy du dv &optional (bilinear 0) (corner 1))
  "Program Maxwell 2D engine registers on CH and trigger PIXELS_FROM_MEMORY_SRC_Y0_INT."
  (let ((s-lay (if (= sp 1) (mxv :2d set-src-memory-layout v pitch) (mxv :2d set-src-memory-layout v blocklinear)))
        (d-lay (if (= dp 1) (mxv :2d set-dst-memory-layout v pitch) (mxv :2d set-dst-memory-layout v blocklinear)))
        (mode (logior (if (= corner 1)
                          (mxw :2d set-pixels-from-memory-sample-mode (origin corner))
                          (mxw :2d set-pixels-from-memory-sample-mode (origin center)))
                      (if (= bilinear 1)
                          (mxw :2d set-pixels-from-memory-sample-mode (filter bilinear))
                          (mxw :2d set-pixels-from-memory-sample-mode (filter point))))))
    (setf (reg-2d ch set-src-format) sfmt
          (reg-2d ch set-dst-format) dfmt
          (reg-2d ch set-src-memory-layout) s-lay
          (reg-2d ch set-dst-memory-layout) d-lay
          (reg-2d ch set-src-block-size) (ash sbh 4)
          (reg-2d ch set-dst-block-size) (ash dbh 4)
          (reg-2d ch set-src-pitch) spitch
          (reg-2d ch set-dst-pitch) dpitch
          (reg-2d ch set-src-width) sw
          (reg-2d ch set-src-height) sh
          (reg-2d ch set-src-depth) 1
          (reg-2d ch set-dst-width) dsw
          (reg-2d ch set-dst-height) dsh
          (reg-2d ch set-dst-depth) 1
          (reg-2d ch set-dst-layer) 0
          (reg-2d ch set-src-offset-upper) (ldb (byte 8 32) sbase)
          (reg-2d ch set-src-offset-lower) (ldb (byte 32 0) sbase)
          (reg-2d ch set-dst-offset-upper) (ldb (byte 8 32) dbase)
          (reg-2d ch set-dst-offset-lower) (ldb (byte 32 0) dbase)
          (reg-2d ch set-pixels-from-memory-dst-x0) dx
          (reg-2d ch set-pixels-from-memory-dst-y0) dy
          (reg-2d ch set-pixels-from-memory-dst-width) dw
          (reg-2d ch set-pixels-from-memory-dst-height) dh
          (reg-2d ch set-pixels-from-memory-du-dx-frac) (ldb (byte 32 0) du)
          (reg-2d ch set-pixels-from-memory-du-dx-int) (ldb (byte 32 32) du)
          (reg-2d ch set-pixels-from-memory-dv-dy-frac) (ldb (byte 32 0) dv)
          (reg-2d ch set-pixels-from-memory-dv-dy-int) (ldb (byte 32 32) dv)
          (reg-2d ch set-pixels-from-memory-src-x0-frac) (ldb (byte 32 0) sx)
          (reg-2d ch set-pixels-from-memory-src-x0-int) (ldb (byte 32 32) sx)
          (reg-2d ch set-pixels-from-memory-src-y0-frac) (ldb (byte 32 0) sy)
          (reg-2d ch set-pixels-from-memory-sample-mode) mode)
    (mx-2d-method ch (mxr :2d pixels-from-memory-src-y0-int) (ldb (byte 32 32) sy) 1)))

(defun run-gpu-blit-offload-tests ()
  (when (and (find-package :isa.vk) (find-symbol "MAKE-VK-MODEL" :isa.vk))
    (let ((model (funcall (find-symbol "MAKE-VK-MODEL" :isa.vk))))
      (set (find-symbol "*PRESENT-ARENA*" :present)
           (funcall (find-symbol "VKM-ARENA" :isa.vk) model))
      (set (find-symbol "*VK-REFERENCE-MODEL*" :isa.vk) model)))
  (maxwell-reset)
  (gmmu-reset)
  ;; Map 3 distinct 64 KiB guest surfaces + 1 PA-aliased GVA pointing at surface A.
  (let* ((va-a #x10000000) (pa-a #x100000000)
         (va-b #x10040000) (pa-b #x100040000)
         (va-c #x10080000) (pa-c #x100080000)
         (va-alias #x100C0000)
         (w 32) (h 16) (pitch (* w 4)) (span (* pitch h))
         (fmt-rgba8 #xD5)       ; A8B8G8R8 (UNORM)
         (fmt-srgb  #xD6)       ; A8B8G8R8_SRGB
         (code-rgba8 (mx-color-texfmt fmt-rgba8))
         (ch (maxwell-channel-open))
         (open-rc (present:present-open 64 64 2))
         (p present:*present*)
         (rc present:*rtcache*))
    (t-check "present-open rc" open-rc 0)
    (t-check "presenter opened" (if (and p (/= (present:pr-open p) 0)) 1 0) 1)
    (gmmu-map va-a pa-a #x10000 0)
    (gmmu-map va-b pa-b #x10000 0)
    (gmmu-map va-c pa-c #x10000 0)
    (gmmu-map va-alias pa-a #x10000 0)
    (core:rtcache-reset)
    (present::texcache-reset)
    ;; Seed two GPU-resident linear RGBA8 render targets in rtcache (slots 0 and 1, image IDs 10 and 11).
    (core:rtcache-record 0 10 1 va-a w h 1 code-rgba8 (gfx-code texture-layout linear) pitch 0 span 0)
    (core:rtcache-record 1 11 1 va-b w h 1 code-rgba8 (gfx-code texture-layout linear) pitch 0 span 0)
    (present:rtcache-mark-dirty 10)
    (present:rtcache-mark-dirty 11)
    (let ((gen-before (present:rtcache-write-gen 11)))
      ;; 1. Positive 1:1 same-format RT-to-RT subrect blit -> GPU offloaded, 0 mx-before-read stalls!
      (setq *t-before-reads* 0)
      (t-setup-2d-blit ch va-a va-b fmt-rgba8 fmt-rgba8 1 1 0 0 pitch pitch w h w h
                       4 2 16 8 (ash 2 32) (ash 1 32) #x100000000 #x100000000 0 1)
      (t-check "1:1 gpu blit count" *mx-blits-gpu* 1)
      (t-check "1:1 zero before-read stalls" *t-before-reads* 0)
      (t-check "1:1 dst write-gen bumped" (> (present:rtcache-write-gen 11) gen-before) t)
      (t-check "1:1 copy-image serial" (gfx-ref *mx-gfx* copy-image serial) 1)
      (t-check "1:1 copy-image dst-x" (gfx-ref *mx-gfx* copy-image dst-x) 4)
      (t-check "1:1 copy-image dst-y" (gfx-ref *mx-gfx* copy-image dst-y) 2)
      (t-check "1:1 copy-image dst-w" (gfx-ref *mx-gfx* copy-image dst-w) 16)
      (t-check "1:1 copy-image dst-h" (gfx-ref *mx-gfx* copy-image dst-h) 8)
      (t-check "1:1 copy-image src-x" (gfx-ref *mx-gfx* copy-image src-x) 2)
      (t-check "1:1 copy-image src-y" (gfx-ref *mx-gfx* copy-image src-y) 1))

    ;; 2. Guardrail: self-blit (src == dst) MUST fall back to CPU.
    (setq *t-before-reads* 0)
    (t-setup-2d-blit ch va-a va-a fmt-rgba8 fmt-rgba8 1 1 0 0 pitch pitch w h w h
                     0 0 8 8 0 0 #x100000000 #x100000000 0 1)
    (t-check "self-blit refused gpu" *mx-blits-gpu* 1)
    (t-check "self-blit fell back to cpu" (> *t-before-reads* 0) t)

    ;; 3. Guardrail: PA-aliased VA (va-alias -> pa-a) MUST fall back to CPU.
    (core:rtcache-record 2 12 1 va-alias w h 1 code-rgba8 (gfx-code texture-layout linear) pitch 0 span 0)
    (present:rtcache-mark-dirty 10)
    (present:rtcache-mark-dirty 12)
    (setq *t-before-reads* 0)
    (t-setup-2d-blit ch va-a va-alias fmt-rgba8 fmt-rgba8 1 1 0 0 pitch pitch w h w h
                     0 0 8 8 0 0 #x100000000 #x100000000 0 1)
    (t-check "pa-alias refused gpu" *mx-blits-gpu* 1)
    (t-check "pa-alias fell back to cpu" (> *t-before-reads* 0) t)
    (core::rtcache-clear-slot rc 2)

    ;; 4. Guardrail: sRGB/format mismatch MUST fall back to CPU.
    (present:rtcache-mark-dirty 10)
    (present:rtcache-mark-dirty 11)
    (setq *t-before-reads* 0)
    (t-setup-2d-blit ch va-a va-b fmt-srgb fmt-rgba8 1 1 0 0 pitch pitch w h w h
                     0 0 8 8 0 0 #x100000000 #x100000000 0 1)
    (t-check "srgb-mismatch refused gpu" *mx-blits-gpu* 1)
    (t-check "srgb-mismatch fell back to cpu" (> *t-before-reads* 0) t)

    ;; 5. Guardrail: layout mismatch (block-linear blit on linear RT) MUST fall back to CPU.
    (present:rtcache-mark-dirty 10)
    (present:rtcache-mark-dirty 11)
    (setq *t-before-reads* 0)
    (t-setup-2d-blit ch va-a va-b fmt-rgba8 fmt-rgba8 0 1 2 0 pitch pitch w h w h
                     0 0 8 8 0 0 #x100000000 #x100000000 0 1)
    (t-check "layout-mismatch refused gpu" *mx-blits-gpu* 1)
    (t-check "layout-mismatch fell back to cpu" (> *t-before-reads* 0) t)

    ;; 6. Guardrail: clean dst partial subrect MUST fall back; full-surface overwrite of clean dst IS allowed.
    (present:rtcache-mark-dirty 10)
    (setf (aref (present:rtc-dirty rc) 1) 0)
    (core::rtcache-dirty-remove rc 1)
    (setq *t-before-reads* 0)
    (t-setup-2d-blit ch va-a va-b fmt-rgba8 fmt-rgba8 1 1 0 0 pitch pitch w h w h
                     0 0 8 8 0 0 #x100000000 #x100000000 0 1)
    (t-check "clean-dst partial refused gpu" *mx-blits-gpu* 1)
    (t-check "clean-dst partial fell back" (> *t-before-reads* 0) t)
    (present:rtcache-mark-dirty 10)
    (setf (aref (present:rtc-dirty rc) 1) 0)
    (core::rtcache-dirty-remove rc 1)
    (setq *t-before-reads* 0)
    (t-setup-2d-blit ch va-a va-b fmt-rgba8 fmt-rgba8 1 1 0 0 pitch pitch w h w h
                     0 0 w h 0 0 #x100000000 #x100000000 0 1)
    (t-check "clean-dst full-surface offloaded" *mx-blits-gpu* 2)
    (t-check "clean-dst full-surface zero stalls" *t-before-reads* 0)
    (t-check "clean-dst marked dirty after blit" (aref (present:rtc-dirty rc) 1) 1)

    ;; 7. Positive block-linear 1:1 RT-to-RT blit with matching block-height.
    (let* ((bh 2) (bl-span (mx-bl-size (* w 4) h 1 bh 0)))
      (core:rtcache-record 3 13 1 va-c w h 1 code-rgba8 (gfx-code texture-layout block-linear) 0 bh bl-span 0)
      (core:rtcache-record 4 14 1 (+ va-c #x4000) w h 1 code-rgba8 (gfx-code texture-layout block-linear) 0 bh bl-span 0)
      (present:rtcache-mark-dirty 13)
      (present:rtcache-mark-dirty 14)
      (setq *t-before-reads* 0)
      (t-setup-2d-blit ch va-c (+ va-c #x4000) fmt-rgba8 fmt-rgba8 0 0 bh bh 0 0 w h w h
                       0 0 w h 0 0 #x100000000 #x100000000 0 1)
      (t-check "block-linear 1:1 offloaded" *mx-blits-gpu* 3)
      (t-check "block-linear 1:1 zero stalls" *t-before-reads* 0)
      ;; Wrong block-height -> must refuse!
      (setq *t-before-reads* 0)
      (t-setup-2d-blit ch va-c (+ va-c #x4000) fmt-rgba8 fmt-rgba8 0 0 3 bh 0 0 w h w h
                       0 0 w h 0 0 #x100000000 #x100000000 0 1)
      (t-check "block-linear bh-mismatch refused" *mx-blits-gpu* 3)
      (t-check "block-linear bh-mismatch fell back" (> *t-before-reads* 0) t))

    ;; 8. Positive scaled bilinear RT-to-RT blit (32x16 -> 16x8, du=2.0, dv=2.0, bilinear=1, origin=CENTER) -> GPU offloaded!
    (present:rtcache-mark-dirty 10)
    (present:rtcache-mark-dirty 11)
    (setq *t-before-reads* 0)
    (t-setup-2d-blit ch va-a va-b fmt-rgba8 fmt-rgba8 1 1 0 0 pitch pitch w h w h
                     0 0 16 8 0 0 #x200000000 #x200000000 1 0)
    (t-check "scaled bilinear offloaded" *mx-blits-gpu* 4)
    (t-check "scaled bilinear zero stalls" *t-before-reads* 0)
    (t-check "scaled bilinear src-w" (gfx-ref *mx-gfx* copy-image src-w) 32)
    (t-check "scaled bilinear src-h" (gfx-ref *mx-gfx* copy-image src-h) 16)
    (t-check "scaled bilinear dst-w" (gfx-ref *mx-gfx* copy-image dst-w) 16)
    (t-check "scaled bilinear dst-h" (gfx-ref *mx-gfx* copy-image dst-h) 8)
    (t-check "scaled bilinear filter" (gfx-ref *mx-gfx* copy-image filter) (gfx-code filter linear))

    ;; 8a. Guardrail: origin=CORNER + scaled/bilinear MUST fall back to CPU (half-step phase mismatch).
    (present:rtcache-mark-dirty 10)
    (present:rtcache-mark-dirty 11)
    (setq *t-before-reads* 0)
    (t-setup-2d-blit ch va-a va-b fmt-rgba8 fmt-rgba8 1 1 0 0 pitch pitch w h w h
                     0 0 16 8 0 0 #x200000000 #x200000000 1 1)
    (t-check "corner-origin scaled refused" *mx-blits-gpu* 4)
    (t-check "corner-origin scaled fell back" (> *t-before-reads* 0) t)

    ;; 8b. Regression: 2 consecutive mid-frame scaled/converting blits in the same frame from distinct sources
    ;; and distinct dst formats (RGBA8 -> RGBA8 scaled, then RGBA8 -> BGRA8 format-converting) -> both GPU offloaded!
    (let* ((fmt-bgra8 #xCF) ; A8R8G8B8 (UNORM)
           (code-bgra8 (mx-color-texfmt fmt-bgra8))
           (va-d #x100E0000) (pa-d #x100E00000)
           (va-e #x100F0000) (pa-e #x100F00000))
      (gmmu-map va-d pa-d #x10000 0)
      (gmmu-map va-e pa-e #x10000 0)
      (core:rtcache-record 6 16 1 va-d w h 1 code-bgra8 (gfx-code texture-layout linear) pitch 0 span 0)
      (core:rtcache-record 7 17 1 va-e w h 1 code-rgba8 (gfx-code texture-layout linear) pitch 0 span 0)
      (present:rtcache-mark-dirty 10)
      (present:rtcache-mark-dirty 11)
      (present:rtcache-mark-dirty 16)
      (present:rtcache-mark-dirty 17)
      (setq *t-before-reads* 0)
      (let ((ser0 (gfx-ref *mx-gfx* copy-image serial)))
        ;; Blit 1: va-a -> va-b (RGBA8 scaled bilinear, origin=CENTER)
        (t-setup-2d-blit ch va-a va-b fmt-rgba8 fmt-rgba8 1 1 0 0 pitch pitch w h w h
                         0 0 16 8 0 0 #x200000000 #x200000000 1 0)
        ;; Blit 2 (same frame, distinct src & distinct dst fmt): va-e -> va-d (RGBA8 -> BGRA8, scaled bilinear)
        (t-setup-2d-blit ch va-e va-d fmt-rgba8 fmt-bgra8 1 1 0 0 pitch pitch w h w h
                         0 0 16 8 0 0 #x200000000 #x200000000 1 0)
        (t-check "2 consecutive mid-frame blits offloaded" *mx-blits-gpu* 6)
        (t-check "2 consecutive mid-frame zero stalls" *t-before-reads* 0)
        (t-check "2 consecutive mid-frame serial +2" (gfx-ref *mx-gfx* copy-image serial) (+ ser0 2)))
      ;; Guardrail: integer-bilinear (A8B8G8R8_UINT with bilinear=1) MUST fall back to CPU!
      (let* ((fmt-u8 #xD9) ; A8B8G8R8_UINT
             (code-u8 (mx-color-texfmt fmt-u8)))
        (core:rtcache-record 6 16 1 va-d w h 1 code-u8 (gfx-code texture-layout linear) pitch 0 span 0)
        (present:rtcache-mark-dirty 16)
        (setq *t-before-reads* 0)
        (let ((unconv-before *mx-blits-unconverted*))
          (t-setup-2d-blit ch va-d va-b fmt-u8 fmt-rgba8 1 1 0 0 pitch pitch w h w h
                           0 0 w h 0 0 #x100000000 #x100000000 0 1)
          (t-check "int-to-norm mismatch refused" *mx-blits-gpu* 6)
          (t-check "int-to-norm mismatch unconverted" (> *mx-blits-unconverted* unconv-before) t))
        (core:rtcache-record 7 17 1 (+ va-d #x4000) w h 1 code-u8 (gfx-code texture-layout linear) pitch 0 span 0)
        (present:rtcache-mark-dirty 16)
        (present:rtcache-mark-dirty 17)
        ;; Positive: 1:1 nearest A8B8G8R8_UINT -> A8B8G8R8_UINT MUST offload to GPU!
        (setq *t-before-reads* 0)
        (t-setup-2d-blit ch va-d (+ va-d #x4000) fmt-u8 fmt-u8 1 1 0 0 pitch pitch w h w h
                         0 0 w h 0 0 #x100000000 #x100000000 0 1)
        (t-check "int-nearest 1:1 offloaded" *mx-blits-gpu* 7)
        (t-check "int-nearest 1:1 zero stalls" *t-before-reads* 0)
        ;; Guardrail: integer-bilinear (A8B8G8R8_UINT with bilinear=1) MUST fall back to CPU!
        (present:rtcache-mark-dirty 16)
        (present:rtcache-mark-dirty 17)
        (setq *t-before-reads* 0)
        (t-setup-2d-blit ch va-d (+ va-d #x4000) fmt-u8 fmt-u8 1 1 0 0 pitch pitch w h w h
                         0 0 w h 0 0 #x100000000 #x100000000 1 0)
        (t-check "int-bilinear refused" *mx-blits-gpu* 7)
        (t-check "int-bilinear fell back" (> *t-before-reads* 0) t)
        (core::rtcache-clear-slot rc 7))
      ;; Guardrail: fractional origin (sx = 0.5) MUST fall back to CPU!
      (present:rtcache-mark-dirty 10)
      (present:rtcache-mark-dirty 11)
      (setq *t-before-reads* 0)
      (t-setup-2d-blit ch va-a va-b fmt-rgba8 fmt-rgba8 1 1 0 0 pitch pitch w h w h
                       0 0 16 8 #x80000000 0 #x100000000 #x100000000 0 0)
      (t-check "fractional-origin refused" *mx-blits-gpu* 7)
      (t-check "fractional-origin fell back" (> *t-before-reads* 0) t)
      ;; Guardrail: ORIGIN == CORNER with 1-ULP sub-integer origin (sx = 0xFFFFFFFF) MUST fall back (no off-by-1 shift)!
      (present:rtcache-mark-dirty 10)
      (present:rtcache-mark-dirty 11)
      (setq *t-before-reads* 0)
      (t-setup-2d-blit ch va-a va-b fmt-rgba8 fmt-rgba8 1 1 0 0 pitch pitch w h w h
                       0 0 16 8 #xFFFFFFFF 0 #x100000000 #x100000000 0 1)
      (t-check "corner-subpixel-origin refused" *mx-blits-gpu* 7)
      (t-check "corner-subpixel-origin fell back" (> *t-before-reads* 0) t)
      (core::rtcache-clear-slot rc 6))

    ;; 9. Guardrail: non-contiguous multi-page physical mapping MUST fall back to CPU.
    (let* ((va-nc #x10100000)
           (pa-nc0 #x101000000)
           (pa-nc1 #x101020000) ; non-contiguous 2nd 4 KiB page
           (nc-w 64) (nc-h 32) (nc-pitch (* nc-w 4)) (nc-span (* nc-pitch nc-h)))
      (gmmu-map va-nc pa-nc0 #x1000 0)
      (gmmu-map (+ va-nc #x1000) pa-nc1 #x1000 0)
      (core:rtcache-record 5 15 1 va-nc nc-w nc-h 1 code-rgba8 (gfx-code texture-layout linear) nc-pitch 0 nc-span 0)
      (present:rtcache-mark-dirty 15)
      (present:rtcache-mark-dirty 11)
      (setq *t-before-reads* 0)
      (t-setup-2d-blit ch va-nc va-b fmt-rgba8 fmt-rgba8 1 1 0 0 nc-pitch pitch nc-w nc-h w h
                       0 0 8 8 0 0 #x100000000 #x100000000 0 1)
      (t-check "non-contiguous PA span refused gpu" *mx-blits-gpu* 7)
      (t-check "non-contiguous PA span fell back" (> *t-before-reads* 0) t)
      (core::rtcache-clear-slot rc 5))

    (present:present-close)
    (if (= *t-fail* 0)
        (format t "PASS: gpu_blit_offload (~D GPU blits, 0 failures)~%" *mx-blits-gpu*)
        (error "gpu_blit_offload failed with ~D errors" *t-fail*))))

(run-gpu-blit-offload-tests)
