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
  ;; 6. Vulkan same-bit-width uncompressed color RT aliasing: A2B10G10R10 (64) <-> A2R10G10B10 (58) and siblings.
  (let ((fmt-abgr10 (vk-value VK_FORMAT_A2B10G10R10_UNORM_PACK32))
        (fmt-argb10 (vk-value VK_FORMAT_A2R10G10B10_UNORM_PACK32))
        (fmt-bgra8 (vk-value VK_FORMAT_B8G8R8A8_UNORM))
        (fmt-r32u (vk-value VK_FORMAT_R32_UINT))
        (fmt-rgba16f (vk-value VK_FORMAT_R16G16B16A16_SFLOAT))
        (fmt-bc7 (vk-value VK_FORMAT_BC7_UNORM_BLOCK)))
    (present-target-store p #x30000000 128 128 fmt-abgr10 300 1)
    (multiple-value-bind (hit img)
        (present-tex-rt-lookup p g #x30000000 kind-2d 128 128 1 1 1 fmt-argb10 4 0 0 0)
      (unless (and (= hit 1) (= img 300))
        (error "RT lookup A2B10G10R10->A2R10G10B10 expected (1 300), got (~D ~D)" hit img)))
    (unless (and (present-vk-rt-fmt-alias-p fmt-abgr10 fmt-argb10)
                 (present-vk-rt-fmt-alias-p fmt-rgba fmt-bgra8)
                 (present-vk-rt-fmt-alias-p fmt-rgba fmt-r32u)
                 ;; Extension 16-bit format (VK_FORMAT_A4R4G4B4_UNORM_PACK16 = 1000340000) shares 16-bit class
                 (present-vk-rt-fmt-alias-p (vk-value VK_FORMAT_R5G6B5_UNORM_PACK16) 1000340000))
      (error "color format compatibility class alias failed"))
    (when (or (present-vk-rt-fmt-alias-p fmt-rgba fmt-rgba16f)
              (present-vk-rt-fmt-alias-p fmt-rgba fmt-bc7)
              (present-vk-rt-fmt-alias-p fmt-rgba fmt-d24s8)
              (present-vk-rt-fmt-alias-p fmt-rgba 1000156000)
              ;; A8_UNORM ("8-bit alpha") is a distinct compatibility class from R8_UNORM ("8-bit")
              (present-vk-rt-fmt-alias-p (vk-value VK_FORMAT_R8_UNORM) (vk-value VK_FORMAT_A8_UNORM))
              ;; Zero format (VK_FORMAT_UNDEFINED) must never alias any format (especially non-sRGB RTs)
              (present-vk-rt-fmt-alias-p fmt-rgba16f 0)
              (present-vk-rt-fmt-alias-p fmt-abgr10 0)
              (present-vk-rt-fmt-alias-p fmt-d24s8 0)
              (present-vk-rt-fmt-alias-p 0 fmt-rgba16f))
      (error "incompatible width/compressed/depth/YCbCr/zero alias must be rejected")))
  ;; 7. Concrete host image format clamping: a non-RT color image at a depth-RT address must NEVER
  ;;    be promoted to a depth/stencil format or aspect, while a depth crop/mipchain keeps its depth format.
  (let ((fmt-r32g32u (vk-value VK_FORMAT_R32G32_UINT))
        (fmt-d32f (vk-value VK_FORMAT_D32_SFLOAT))
        (fmt-bgra8 (vk-value VK_FORMAT_B8G8R8A8_UNORM))
        (orig-ifmt (symbol-function 'host-vkp-image-format))
        (orig-imut (symbol-function 'host-vkp-image-mutable)))
    (unwind-protect
        (progn
          ;; Even with stubbed host-vkp-image-format = 0, a non-RT image ID at #x10000000 must not alias D24S8.
          (multiple-value-bind (vkf depth has-stencil)
              (present-resolve-tex-format p 1 #x10000000 999 0 1)
            (unless (and (= vkf fmt-rgba) (not depth) (not has-stencil))
              (error "stub non-RT image at depth address expected (~D nil nil), got (~D ~S ~S)"
                     fmt-rgba vkf depth has-stencil)))
          ;; Concrete non-mutable R32G32_UINT texcache image (id 401) at D24S8 RT address with d24s8-alias-p = 1.
          (setf (symbol-function 'host-vkp-image-format)
                (lambda (img)
                  (case img
                    (401 fmt-r32g32u)
                    (402 fmt-d24s8)
                    (403 fmt-d32f)
                    (404 fmt-bgra8)
                    (405 fmt-bgra8)
                    (otherwise 0)))
                (symbol-function 'host-vkp-image-mutable)
                (lambda (img) (if (= img 404) 1 0)))
          (multiple-value-bind (vkf depth has-stencil)
              (present-resolve-tex-format p 1 #x10000000 401 0 1)
            (unless (and (= vkf fmt-r32g32u) (not depth) (not has-stencil))
              (error "concrete R32G32_UINT image must stay color (~D nil nil), got (~D ~S ~S)"
                     fmt-r32g32u vkf depth has-stencil)))
          ;; Concrete depth crop/mipchain (id 402 /= rt-img 100) keeps D24_UNORM_S8_UINT + stencil.
          (multiple-value-bind (vkf depth has-stencil)
              (present-resolve-tex-format p 1 #x10000000 402 0 1)
            (unless (and (= vkf fmt-d24s8) depth has-stencil)
              (error "concrete D24S8 crop expected (~D t t), got (~D ~S ~S)"
                     fmt-d24s8 vkf depth has-stencil)))
          ;; Concrete D32_SFLOAT depth image (id 403) keeps D32_SFLOAT even when d24s8-alias-p = 0.
          (multiple-value-bind (vkf depth has-stencil)
              (present-resolve-tex-format p 1 #x10000000 403 0 0)
            (unless (and (= vkf fmt-d32f) depth (not has-stencil))
              (error "concrete D32F image expected (~D t nil), got (~D ~S ~S)"
                     fmt-d32f vkf depth has-stencil)))
          ;; Mutable BGRA8 image (id 404) permits same-class RGBA8 view; immutable BGRA8 (id 405) clamps to BGRA8.
          (multiple-value-bind (vkf depth has-stencil)
              (present-resolve-tex-format p 1 #x90000000 404 0 0)
            (unless (and (= vkf fmt-rgba) (not depth) (not has-stencil))
              (error "mutable BGRA8->RGBA8 expected (~D nil nil), got (~D ~S ~S)"
                     fmt-rgba vkf depth has-stencil)))
          (multiple-value-bind (vkf depth has-stencil)
              (present-resolve-tex-format p 1 #x90000000 405 0 0)
            (unless (and (= vkf fmt-bgra8) (not depth) (not has-stencil))
              (error "immutable BGRA8 clamp expected (~D nil nil), got (~D ~S ~S)"
                     fmt-bgra8 vkf depth has-stencil))))
      (setf (symbol-function 'host-vkp-image-format) orig-ifmt
            (symbol-function 'host-vkp-image-mutable) orig-imut)))
  (format t "present_vk_d24s8_alias: ok~%"))
