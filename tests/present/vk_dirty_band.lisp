;;;; vk_dirty_band.lisp - Vulkan present-tex-cache-sync partial dirty-band upload parity tests (texup.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defparameter *vk-band-uploads* nil)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun test-vk-upload (p image bgva code host-vkf dec-kind out-bpp
                       tx-mode host-bpp bpp w h base-w base-h base-d layers levels tex-flags
                       level layer d-slice y-base z-base reg-size lin-bytes dec-bytes repack-bytes
                       wb rows full-rows bl bh bd pitch srgb-astc st-off
                       has-ds-stencil can-flush gather-slice gather-band band-gy0 band-ngobs slot)
  (declare (ignorable p code host-vkf dec-kind out-bpp tx-mode host-bpp bpp
                      base-w base-h base-d layers levels tex-flags level layer d-slice
                      z-base reg-size lin-bytes dec-bytes repack-bytes wb full-rows bl bh bd
                      pitch srgb-astc st-off has-ds-stencil can-flush gather-slice gather-band
                      band-gy0 band-ngobs slot))
  (push (list bgva y-base w h rows) *vk-band-uploads*)
  (if (= image 0) 77 image))

(defun test-vk-hash (gva bytes) (declare (ignore gva bytes)) #x123456789ABCDEF0)
(defun test-vk-pitch-hash (gva wb pitch rows) (declare (ignore gva wb pitch rows)) #xCAFEBABE)
(defun test-vk-row-bytes (comps w) (declare (ignore comps)) w)
(defun test-vk-block-rows (comps h) (declare (ignore comps)) h)
(defun test-vk-mip-bh (bh rows level) (declare (ignore rows level)) bh)
(defun test-vk-mip-bd (bd d level) (declare (ignore d level)) bd)
(defun test-vk-bl-gobs-x (wb) (ash (+ wb 63) -6))
(defun test-vk-bl-size (wb rows d bh bd)
  (declare (ignore d bd))
  (let* ((gobs-x (ash (+ wb 63) -6))
         (blk-rows (ash 8 bh))
         (nblk (floor (+ rows blk-rows -1) blk-rows)))
    (* (the (unsigned-byte 64) gobs-x) (the (unsigned-byte 64) (ash 512 bh)) (the (unsigned-byte 64) nblk))))
(defun test-vk-band-step (win bl vkf-p dec-kind tx-mode lw lh lwb lrows lbh fmt-bh out-bpp host-bpp)
  (declare (ignore win bl vkf-p dec-kind tx-mode lw lh lwb lbh fmt-bh out-bpp host-bpp))
  lrows)

(defun run-bl-sync (p gva w h bh total-bytes gen)
  (let ((wb w) (rows h) (bl t) (bl-flag 1) (pitch 0) (vkf 9) (host-vkf 9))
    (present-tex-cache-sync
     (p gva #x18116 vkf host-vkf 0 1 0 1 1 1 1
      nil 1 w h 1 wb rows bl bl-flag 1 bh 0 pitch
      1 bh 0 0 -1
      t rows nil total-bytes total-bytes gen)
     :upload-fn test-vk-upload
     :hash-fn test-vk-hash
     :pitch-band-hash-fn test-vk-pitch-hash
     :row-bytes-fn test-vk-row-bytes
     :block-rows-fn test-vk-block-rows
     :mip-bh-fn test-vk-mip-bh
     :mip-bd-fn test-vk-mip-bd
     :bl-size-fn test-vk-bl-size
     :band-step-fn test-vk-band-step
     :bl-gobs-x-fn test-vk-bl-gobs-x
     :on-refuse (lambda (why) (error "unexpected refuse ~A" why))
     :on-made nil)))

(defun run-pitch-sync (p gva w h pitch total-bytes gen)
  (let ((wb (* w 4)) (rows h) (bl nil) (bl-flag 0) (vkf 37) (host-vkf 37))
    (present-tex-cache-sync
     (p gva #x18117 vkf host-vkf 0 4 0 4 4 4 1
      nil 1 w h 1 wb rows bl bl-flag 1 0 0 pitch
      0 0 0 0 -1
      t rows nil total-bytes total-bytes gen)
     :upload-fn test-vk-upload
     :hash-fn test-vk-hash
     :pitch-band-hash-fn test-vk-pitch-hash
     :row-bytes-fn (lambda (comps lw) (declare (ignore comps)) (* lw 4))
     :block-rows-fn test-vk-block-rows
     :mip-bh-fn test-vk-mip-bh
     :mip-bd-fn test-vk-mip-bd
     :bl-size-fn test-vk-bl-size
     :band-step-fn test-vk-band-step
     :bl-gobs-x-fn test-vk-bl-gobs-x
     :on-refuse (lambda (why) (error "unexpected refuse ~A" why))
     :on-made nil)))

(defun vk-dirty-band-main ()
  (let ((p *present*))
    (present-open 64 64 0)
    (present-frame p)
    (texcache-reset)

    ;; 1. Block-linear 2048x4096 R8 (bh=4 -> 128 rows/strip, 256 KiB/strip)
    (let* ((base #x10000000)
           (size (* 8 1024 1024))
           (strip (* 32 (ash 512 4))))
      (setq *vk-band-uploads* nil)
      (check "bl initial upload returns image" (run-bl-sync p base 2048 4096 4 size 1) 77)
      (check "bl initial upload is full level"
             (reverse *vk-band-uploads*)
             (list (list base 0 2048 4096 4096)))

      ;; Clean re-sync does 0 uploads
      (setq *vk-band-uploads* nil)
      (check "bl clean re-sync returns image" (run-bl-sync p base 2048 4096 4 size 2) 77)
      (check "bl clean re-sync does 0 uploads" *vk-band-uploads* nil)

      ;; Tight dirty write inside strip 4 -> uploads ONLY [512, 640)
      (texcache-mark-dirty-range (+ base (* 4 strip) #x1000) #x1000)
      (setq *vk-band-uploads* nil)
      (check "bl strip-4 partial sync returns image" (run-bl-sync p base 2048 4096 4 size 3) 77)
      (check "bl strip-4 partial uploads only rows 512..640"
             (reverse *vk-band-uploads*)
             (list (list (+ base (* 4 strip)) 512 2048 128 128)))

      ;; Dirty write straddling strips 4..5 -> uploads ONLY [512, 768)
      (texcache-mark-dirty-range (+ base (* 5 strip) -16) 32)
      (setq *vk-band-uploads* nil)
      (run-bl-sync p base 2048 4096 4 size 4)
      (check "bl straddle 4..5 uploads only rows 512..768"
             (reverse *vk-band-uploads*)
             (list (list (+ base (* 4 strip)) 512 2048 256 256))))

    ;; 2. Non-block-aligned height (2048x200, bh=4): padding write past row 200 skips upload
    (texcache-reset)
    (let* ((base #x20000000)
           (strip (* 32 (ash 512 4)))
           (size (* 3 strip)))
      (setq *vk-band-uploads* nil)
      (run-bl-sync p base 2048 200 4 size 1)
      (check "bl 200h initial full upload" (length *vk-band-uploads*) 1)
      (texcache-mark-dirty-range (+ base (* 2 strip)) 4096)
      (setq *vk-band-uploads* nil)
      (run-bl-sync p base 2048 200 4 size 2)
      (check "bl 200h padding-only write skips upload" *vk-band-uploads* nil))

    ;; 3. Pitch-linear 1024x512 RGBA8 (pitch=4096): dirty write on rows 10..12 uploads ONLY 3 rows
    (texcache-reset)
    (let ((base #x30000000)
          (size (* 512 4096)))
      (setq *vk-band-uploads* nil)
      (run-pitch-sync p base 1024 512 4096 size 1)
      (check "pitch initial upload is full 512 rows"
             (reverse *vk-band-uploads*)
             (list (list base 0 1024 512 512)))
      (texcache-mark-dirty-range (+ base (* 10 4096) 4095) (+ 4096 2))
      (setq *vk-band-uploads* nil)
      (run-pitch-sync p base 1024 512 4096 size 2)
      (check "pitch dirty rows 10..12 uploads only 3 rows"
             (reverse *vk-band-uploads*)
             (list (list (+ base (* 10 4096)) 10 1024 3 3))))

    (present-close)
    (format t "PASS: vk_dirty_band~%")))

(vk-dirty-band-main)
