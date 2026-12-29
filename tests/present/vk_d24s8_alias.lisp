;;;; vk_d24s8_alias.lisp - unit test for D24S8 / promoted D32_SFLOAT_S8_UINT depth-RT aliasing.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(setf (symbol-function 'present-surface-vk-format) (lambda (code) code))
(setf (symbol-function 'vk-format-of)
      (lambda (code kind)
        (declare (ignore code kind))
        (vk-value VK_FORMAT_R8G8B8A8_UNORM)))
(setf (symbol-function 'vk-decode-format-of)
      (lambda (code)
        (declare (ignore code))
        0))

(let* ((p (make-present))
       (g (make-gfx))
       (fmt-rgba (vk-value VK_FORMAT_R8G8B8A8_UNORM))
       (fmt-d24s8 (vk-value VK_FORMAT_D24_UNORM_S8_UINT))
       (fmt-d32fs8 (vk-value VK_FORMAT_D32_SFLOAT_S8_UINT))
       (kind-2d (gfx-code texture-kind d2)))
  (present-reset-common p)
  (rtcache-reset)
  (present-reset-caches)
  ;; Register two depth targets: D24_UNORM_S8_UINT and AMD-promoted D32_SFLOAT_S8_UINT.
  (present-target-store p #x10000000 128 128 fmt-d24s8 100 1)
  (present-target-store p #x20000000 128 128 fmt-d32fs8 200 1)
  ;; 1. present-resolve-tex-format with d24s8-alias-p = 1 over D24_UNORM_S8_UINT target.
  (multiple-value-bind (vkf depth has-stencil)
      (present-resolve-tex-format p 1 #x10000000 100 0 1)
    (unless (and (= vkf fmt-d24s8) depth has-stencil)
      (error "D24S8 alias expected (~D t t), got (~D ~S ~S)" fmt-d24s8 vkf depth has-stencil)))
  ;; 2. present-resolve-tex-format with d24s8-alias-p = 1 over promoted D32_SFLOAT_S8_UINT target.
  (multiple-value-bind (vkf depth has-stencil)
      (present-resolve-tex-format p 1 #x20000000 200 0 1)
    (unless (and (= vkf fmt-d32fs8) depth has-stencil)
      (error "D32FS8 alias expected (~D t t), got (~D ~S ~S)" fmt-d32fs8 vkf depth has-stencil)))
  ;; 3. present-resolve-tex-format with d24s8-alias-p = 0 must NOT alias either depth target.
  (multiple-value-bind (vkf depth has-stencil)
      (present-resolve-tex-format p 1 #x20000000 200 0 0)
    (unless (and (= vkf fmt-rgba) (not depth) (not has-stencil))
      (error "non-alias expected (~D nil nil), got (~D ~S ~S)" fmt-rgba vkf depth has-stencil)))
  ;; 4. present-tex-rt-lookup with d24s8-alias-p = 1 hits both D24_UNORM_S8_UINT and D32_SFLOAT_S8_UINT targets.
  (multiple-value-bind (hit img)
      (present-tex-rt-lookup p g #x10000000 kind-2d 128 128 1 1 1 fmt-rgba 4 0 1 0)
    (unless (and (= hit 1) (= img 100))
      (error "RT lookup D24S8 alias expected (1 100), got (~D ~D)" hit img)))
  (multiple-value-bind (hit img)
      (present-tex-rt-lookup p g #x20000000 kind-2d 128 128 1 1 1 fmt-rgba 4 0 1 0)
    (unless (and (= hit 1) (= img 200))
      (error "RT lookup D32FS8 alias expected (1 200), got (~D ~D)" hit img)))
  ;; 5. present-tex-rt-lookup with d24s8-alias-p = 0 misses RGBA over D32_SFLOAT_S8_UINT.
  (multiple-value-bind (hit img)
      (present-tex-rt-lookup p g #x20000000 kind-2d 128 128 1 1 1 fmt-rgba 4 0 0 0)
    (unless (and (= hit 0) (= img 0))
      (error "RT lookup non-alias expected (0 0), got (~D ~D)" hit img)))
  (format t "present_vk_d24s8_alias: ok~%"))
