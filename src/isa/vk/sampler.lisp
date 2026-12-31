;;;; sampler.lisp - samplers, image views and pushed texture descriptors from the abstract state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The emitter's texture side (emit.lisp has the rest): a VkSampler from
;;;; element i of the abstract SAMPLER group, a VkImageView with a component
;;;; mapping, and the texture set's descriptors pushed for a draw
;;;; (VK_KHR_push_descriptor). Canonical values become Vulkan's here: the
;;;; address modes and filters Vulkan lacks take their nearest Vulkan
;;;; equivalent (the RSX's GL-style CLAMP is clamp to edge, its mirror-once
;;;; modes mirror clamp to edge, convolution filters linear). The build's
;;;; device decides at build time (limits.lisp): anisotropy and its maximum,
;;;; mirror clamp to edge, custom border colours (else the nearest of
;;;; Vulkan's three). A level-0
;;;; only filter (mipmap-mode none) is nearest mipmapping clamped to LOD
;;;; 0.25, as Vulkan's specification advises for GL's non-mipmap filters.

(in-package :isa.vk)

(define-vk-enum address-mode "VK_SAMPLER_ADDRESS_MODE_")
(define-vk-enum filter "VK_FILTER_")
(define-vk-enum mipmap-mode "VK_SAMPLER_MIPMAP_MODE_")
(define-vk-enum component-swizzle "VK_COMPONENT_SWIZZLE_")

(define-vk-host vkCreateSampler vkDestroySampler vkCreateImageView vkDestroyImageView vkCmdPushDescriptorSet
  vkAllocateDescriptorSets vkUpdateDescriptorSets vkCmdBindDescriptorSets)

(defmacro vk-mirror-clamp ()
  "mirror clamp to edge, or clamp to edge without the feature (the run's device in a dynamic build, VK-FEATURE-RT)"
  (let ((mirror (vk-find-value "VK_SAMPLER_ADDRESS_MODE_MIRROR_CLAMP_TO_EDGE"))
        (clamp (vk-find-value "VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE")))
    (cond ((eq *vk-limits-source* :dynamic) `(if (vk-feature-rt sampler-mirror-clamp-to-edge) ,mirror ,clamp))
          ((vk-feature sampler-mirror-clamp-to-edge) mirror)
          (t clamp))))

(defun vk-address-mode (mode)
  "the VkSamplerAddressMode of a canonical address-mode"
  (declare (type u8 mode))
  (cond ((= mode (gfx-code address-mode clamp)) (vk-value VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE))
        ((or (= mode (gfx-code address-mode mirror-once-clamp))
             (= mode (gfx-code address-mode mirror-once-clamp-to-border))
             (= mode (gfx-code address-mode mirror-clamp-to-edge)))
         (vk-mirror-clamp))
        (t (gfx->vk address-mode mode))))

(defmacro vk-custom-border-p ()
  "can a sampler have any border colour (VK_EXT_custom_border_color, without a format)? A constant, or the run's
   device in a dynamic build (VK-EXTENSION-RT, VK-FEATURE-RT)"
  (if (eq *vk-limits-source* :dynamic)
      '(and (vk-extension-rt "VK_EXT_custom_border_color") (vk-feature-rt custom-border-colors)
            (vk-feature-rt custom-border-color-without-format))
      (and (vk-extension "VK_EXT_custom_border_color") (vk-feature custom-border-colors)
           (vk-feature custom-border-color-without-format) t)))

(defun vk-border-color (gfx i)
  "the VkBorderColor of sampler I: custom, or the nearest of Vulkan's three without the extension"
  (declare (type gfx gfx) (type u8 i))
  (cond ((vk-custom-border-p) (vk-value VK_BORDER_COLOR_FLOAT_CUSTOM_EXT))
        ((< (gs sampler i border-a) 0.5) (vk-value VK_BORDER_COLOR_FLOAT_TRANSPARENT_BLACK))
        ((< (+ (gs sampler i border-r) (gs sampler i border-g) (gs sampler i border-b)) 1.5)
         (vk-value VK_BORDER_COLOR_FLOAT_OPAQUE_BLACK))
        (t (vk-value VK_BORDER_COLOR_FLOAT_OPAQUE_WHITE))))

(defun vk-filter (f)
  (declare (type u8 f))
  (if (= f (gfx-code filter nearest)) (vk-value VK_FILTER_NEAREST) (vk-value VK_FILTER_LINEAR)))

(defun vk-unnorm-address (mode)
  "the VkSamplerAddressMode of canonical address-mode MODE when coordinates are unnormalized"
  (declare (type u8 mode))
  (if (= mode (gfx-code address-mode clamp-to-border))
      (vk-value VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_BORDER)
      (vk-value VK_SAMPLER_ADDRESS_MODE_CLAMP_TO_EDGE)))

(defun vk-border-p (gfx i)
  "does sampler I clamp to its border on some axis?"
  (declare (type gfx gfx) (type u8 i))
  (or (= (gs sampler i address-u) (gfx-code address-mode clamp-to-border))
      (= (gs sampler i address-v) (gfx-code address-mode clamp-to-border))
      (= (gs sampler i address-w) (gfx-code address-mode clamp-to-border))))

(defun vk-emit-sampler (a device gfx i &optional (force-cmp 0))
  "a VkSampler made from element I of the SAMPLER group of GFX -> its handle, 0 on failure;
   when FORCE-CMP is non-zero (and coordinates are normalized), forces compare-enable on
   with VK_COMPARE_OP_LESS_OR_EQUAL if the guest sampler did not enable compare"
  (declare (type vk-arena a) (type (unsigned-byte 64) device) (type gfx gfx) (type u8 i force-cmp))
  (let* ((info (vk-alloc a VkSamplerCreateInfo))
         (custom (vk-alloc a VkSamplerCustomBorderColorCreateInfoEXT))
         (red-info (vk-alloc a VkSamplerReductionModeCreateInfo))
         (out (vk-alloc a VkSampler))
         (unnorm (= (gs texture i unnormalized) 1))
         (none (= (gs sampler i mipmap-mode) (gfx-code mipmap-mode none)))
         (aniso (and (not unnorm) (vk-feature-rt sampler-anisotropy) (> (gs sampler i anisotropy) 1.0)
                     (/= (gs sampler i min-filter) (gfx-code filter nearest))))
         (border (vk-border-p gfx i))
         (cmp-en (if unnorm 0 (if (/= force-cmp 0) 1 (gs sampler i compare-enable))))
         (red (gs sampler i reduction))
         (red-p (and (= cmp-en 0)
                     (vk-feature-rt sampler-filter-minmax)
                     (/= red (gfx-code reduction-mode average))))
         (pnext 0))
    (declare (type (unsigned-byte 64) pnext))
    (when (= (vka-overflow a) 1)
      (return-from vk-emit-sampler 0))
    (when red-p
      (vk-set a VkSamplerReductionModeCreateInfo red-info
              :p-next 0
              :reduction-mode (if (= red (gfx-code reduction-mode min))
                                  (vk-value VK_SAMPLER_REDUCTION_MODE_MIN)
                                  (vk-value VK_SAMPLER_REDUCTION_MODE_MAX)))
      (setq pnext red-info))
    (when (and border (vk-custom-border-p))
      (vk-set a VkSamplerCustomBorderColorCreateInfoEXT custom
              :p-next pnext
              :custom-border-color.float32.0 (gs sampler i border-r)
              :custom-border-color.float32.1 (gs sampler i border-g)
              :custom-border-color.float32.2 (gs sampler i border-b)
              :custom-border-color.float32.3 (gs sampler i border-a)
              :format (vk-value VK_FORMAT_UNDEFINED))
      (setq pnext custom))
    (vk-set a VkSamplerCreateInfo info
            :p-next pnext
            :mag-filter (vk-filter (gs sampler i mag-filter))
            :min-filter (vk-filter (if unnorm (gs sampler i mag-filter) (gs sampler i min-filter)))
            :mipmap-mode (if (and (not unnorm) (= (gs sampler i mipmap-mode) (gfx-code mipmap-mode linear)))
                             (vk-value VK_SAMPLER_MIPMAP_MODE_LINEAR)
                             (vk-value VK_SAMPLER_MIPMAP_MODE_NEAREST))
            :address-mode-u (if unnorm (vk-unnorm-address (gs sampler i address-u)) (vk-address-mode (gs sampler i address-u)))
            :address-mode-v (if unnorm (vk-unnorm-address (gs sampler i address-v)) (vk-address-mode (gs sampler i address-v)))
            :address-mode-w (if unnorm (vk-unnorm-address (gs sampler i address-w)) (vk-address-mode (gs sampler i address-w)))
            :mip-lod-bias (if unnorm 0.0 (gs sampler i lod-bias))
            :anisotropy-enable (if aniso 1 0)
            :max-anisotropy (if aniso (min (gs sampler i anisotropy) (vk-limit-rt max-sampler-anisotropy)) 1.0)
            :compare-enable cmp-en
            :compare-op (if (and (not unnorm) (/= force-cmp 0) (= (gs sampler i compare-enable) 0))
                            (vk-value VK_COMPARE_OP_LESS_OR_EQUAL)
                            (gfx->vk compare-op (gs sampler i compare)))
            :min-lod (if (or unnorm none) 0.0 (gs sampler i min-lod))
            :max-lod (if unnorm 0.0 (if none 0.25 (max (gs sampler i min-lod) (gs sampler i max-lod))))
            :border-color (if border (vk-border-color gfx i) (vk-value VK_BORDER_COLOR_FLOAT_TRANSPARENT_BLACK))
            :unnormalized-coordinates (if unnorm 1 0))
    (if (= (host-vk-create-sampler device info 0 out) (vk-value VK_SUCCESS))
        (vk-read a VkSampler out)
        0)))

(defun vk-emit-image-view (a device image format view-type swizzle aspect levels layers
                           &optional (usage (vk-value VK_IMAGE_USAGE_SAMPLED_BIT)) (base-level 0))
  "a VkImageView of IMAGE (a VkImage): FORMAT, VIEW-TYPE (a VkImageViewType), SWIZZLE four
   canonical component-swizzle codes for R G B A (R in the low byte), ASPECT (VkImageAspectFlags),
   LEVELS levels starting at BASE-LEVEL and LAYERS layers, with explicit VkImageViewUsageCreateInfo USAGE
   (default SAMPLED_BIT) -> its handle, 0 on failure"
  (declare (type vk-arena a) (type (unsigned-byte 64) device image) (type u32 format view-type swizzle aspect)
           (type u32 levels layers usage base-level))
  (let ((info (vk-alloc a VkImageViewCreateInfo))
        (vu (if (/= usage 0) (vk-alloc a VkImageViewUsageCreateInfo) 0))
        (out (vk-alloc a VkImageView)))
    (declare (type (unsigned-byte 64) info vu out))
    (when (= (vka-overflow a) 1)
      (return-from vk-emit-image-view 0))
    (unless (= vu 0)
      (vk-set a VkImageViewUsageCreateInfo vu :usage usage))
    (vk-set a VkImageViewCreateInfo info
            :p-next vu
            :image image :view-type view-type :format format
            :components.r (gfx->vk component-swizzle (ldb (byte 8 0) swizzle))
            :components.g (gfx->vk component-swizzle (ldb (byte 8 8) swizzle))
            :components.b (gfx->vk component-swizzle (ldb (byte 8 16) swizzle))
            :components.a (gfx->vk component-swizzle (ldb (byte 8 24) swizzle))
            :subresource-range.aspect-mask aspect
            :subresource-range.base-mip-level base-level :subresource-range.level-count levels
            :subresource-range.base-array-layer 0 :subresource-range.layer-count layers)
    (if (= (host-vk-create-image-view device info 0 out) (vk-value VK_SUCCESS))
        (vk-read a VkImageView out)
        0)))

;; The shader ABI reserves 32 bindings. A smaller layout keeps the same
;; attachment/storage indices, with a gap after the last available sampler.
(declaim (type u32 *vk-texture-bindings*))
(defparameter *vk-texture-bindings* 32)

(defun vk-texture-writes (a mask views samplers layouts color-view &optional (sto-mask 0) sto-views)
  "-> the VkWriteDescriptorSet (in A) of the combined image samplers of the
   bindings in MASK (bit b: binding b): VIEWS, SAMPLERS and image LAYOUTS
   (VkImageLayout) per binding; with COLOR-VIEW not 0, binding 32, the
   input attachment of the colour attachment read in place; and with STO-MASK
   not 0, storage images at bindings 33..40 from STO-VIEWS. Their set left to
   who writes them; 0 when there is none or A is full"
  (declare (type vk-arena a) (type u32 mask sto-mask) (type (unsigned-byte 64) color-view)
           (type (simple-array (unsigned-byte 64) (32)) views samplers)
           (type (simple-array (unsigned-byte 32) (32)) layouts))
  (when (and (< *vk-texture-bindings* 32) (/= (ash mask (- *vk-texture-bindings*)) 0))
    (return-from vk-texture-writes 0))
  (let* ((sm (logand sto-mask #xFF))
         (n (+ (logcount mask) (if (= color-view 0) 0 1) (logcount sm)))
         (writes (vk-alloc a VkWriteDescriptorSet n))
         (infos (vk-alloc a VkDescriptorImageInfo n))
         (k 0))
    (declare (type u32 sm n k))
    (when (or (= n 0) (= (vka-overflow a) 1))
      (return-from vk-texture-writes 0))
    (dotimes (b 32)
      (when (logbitp b mask)
        (let ((info (vk-elt VkDescriptorImageInfo infos k)))
          (vk-set a VkDescriptorImageInfo info
                  :sampler (aref samplers b) :image-view (aref views b) :image-layout (aref layouts b))
          (vk-set a VkWriteDescriptorSet (vk-elt VkWriteDescriptorSet writes k)
                  :dst-binding b :descriptor-count 1
                  :descriptor-type (vk-value VK_DESCRIPTOR_TYPE_COMBINED_IMAGE_SAMPLER)
                  :p-image-info info)
          (setq k (+ k 1)))))
    (unless (= color-view 0)
      (let ((info (vk-elt VkDescriptorImageInfo infos k)))
        (vk-set a VkDescriptorImageInfo info :sampler 0 :image-view color-view
                :image-layout (vk-value VK_IMAGE_LAYOUT_GENERAL))
        (vk-set a VkWriteDescriptorSet (vk-elt VkWriteDescriptorSet writes k)
                :dst-binding 32 :descriptor-count 1
                :descriptor-type (vk-value VK_DESCRIPTOR_TYPE_INPUT_ATTACHMENT) :p-image-info info)
        (setq k (+ k 1))))
    (when (and (/= sm 0) sto-views)
      (let ((sv sto-views))
        (declare (type (simple-array (unsigned-byte 64) (8)) sv))
        (dotimes (s 8)
          (when (logbitp s sm)
            (let ((info (vk-elt VkDescriptorImageInfo infos k)))
              (vk-set a VkDescriptorImageInfo info :sampler 0 :image-view (aref sv s)
                      :image-layout (vk-value VK_IMAGE_LAYOUT_GENERAL))
              (vk-set a VkWriteDescriptorSet (vk-elt VkWriteDescriptorSet writes k)
                      :dst-binding (+ 33 s) :descriptor-count 1
                      :descriptor-type (vk-value VK_DESCRIPTOR_TYPE_STORAGE_IMAGE) :p-image-info info)
              (setq k (+ k 1)))))))
    writes))

(defun vk-frag-sto-writes (a sto-mask sto-views)
  "VkWriteDescriptorSet array in arena A for fragment storage images (set 3, bindings 33..40) -> address, or 0."
  (declare (type vk-arena a) (type u32 sto-mask) (type (simple-array (unsigned-byte 64) (8)) sto-views))
  (let* ((sm (logand sto-mask #xFF))
         (n (logcount sm))
         (infos (vk-alloc a VkDescriptorImageInfo n))
         (writes (vk-alloc a VkWriteDescriptorSet n))
         (k 0))
    (declare (type u32 sm n k) (type (unsigned-byte 64) infos writes))
    (when (or (= n 0) (= (vka-overflow a) 1))
      (return-from vk-frag-sto-writes 0))
    (dotimes (s 8)
      (when (logbitp s sm)
        (let ((info (vk-elt VkDescriptorImageInfo infos k)))
          (vk-set a VkDescriptorImageInfo info :sampler 0 :image-view (aref sto-views s)
                  :image-layout (vk-value VK_IMAGE_LAYOUT_GENERAL))
          (vk-set a VkWriteDescriptorSet (vk-elt VkWriteDescriptorSet writes k)
                  :dst-binding (+ 33 s) :descriptor-count 1
                  :descriptor-type (vk-value VK_DESCRIPTOR_TYPE_STORAGE_IMAGE) :p-image-info info)
          (setq k (+ k 1)))))
    writes))

(defun vk-emit-push-descriptors (a cb layout n writes)
  "push the N descriptors of WRITES into set 0 of LAYOUT (vkCmdPushDescriptorSet)"
  (declare (type vk-arena a) (type (unsigned-byte 64) cb layout writes) (type u32 n) (ignorable a))
  (host-vk-cmd-push-descriptor-set cb (vk-value VK_PIPELINE_BIND_POINT_GRAPHICS) layout 0 n writes)
  1)

(defun vk-emit-descriptor-set (a cb layout device pool set-layout n writes &optional (set-index 0))
  "the N descriptors of WRITES in a new set of POOL (of SET-LAYOUT), bound as set SET-INDEX of LAYOUT
   (vkAllocateDescriptorSets, vkUpdateDescriptorSets, vkCmdBindDescriptorSets): 1, or 0 when POOL
   has no set left or A is full"
  (declare (type vk-arena a) (type (unsigned-byte 64) cb layout device pool set-layout writes) (type u32 n set-index))
  (let ((info (vk-alloc a VkDescriptorSetAllocateInfo 1))
        (sl (vk-alloc a VkDescriptorSetLayout 1))
        (out (vk-alloc a VkDescriptorSet 1)))
    (declare (type (unsigned-byte 64) info sl out))
    (when (or (= (vka-overflow a) 1) (= pool 0))
      (return-from vk-emit-descriptor-set 0))
    (vk-set a VkDescriptorSetLayout sl set-layout)
    (vk-set a VkDescriptorSetAllocateInfo info :descriptor-pool pool :descriptor-set-count 1 :p-set-layouts sl)
    (unless (= (host-vk-allocate-descriptor-sets device info out) (vk-value VK_SUCCESS))
      (return-from vk-emit-descriptor-set 0))
    (let ((set (vk-read a VkDescriptorSet out)))
      (dotimes (i n)
        (vk-set a VkWriteDescriptorSet (vk-elt VkWriteDescriptorSet writes i) :dst-set set))
      (host-vk-update-descriptor-sets device n writes 0 0)
      (host-vk-cmd-bind-descriptor-sets cb (vk-value VK_PIPELINE_BIND_POINT_GRAPHICS) layout set-index 1 out 0 0))
    1))

(defmacro vk-emit-descriptors (a cb layout device pool set-layout n writes)
  "set 0's descriptors, N of WRITES, for the next draws (gfx DESCRIPTOR), by the cheapest plan the device
   takes (VK-OP-CASE): pushed, or a set written and bound. 1, or 0 when none could be made"
  (let ((p (gensym "P")))
    `(vk-op-case descriptor ()
       ("vkCmdPushDescriptorSet"
        (let ((,p ,pool))
          (declare (type (unsigned-byte 64) ,p))
          (if (= ,p 0)
              (vk-emit-push-descriptors ,a ,cb ,layout ,n ,writes)
              (vk-emit-descriptor-set ,a ,cb ,layout ,device ,p ,set-layout ,n ,writes))))
       ("vkCmdBindDescriptorSets" (vk-emit-descriptor-set ,a ,cb ,layout ,device ,pool ,set-layout ,n ,writes))
       (t 0))))

(defun vk-destroy-sampler (device sampler)
  (declare (type (unsigned-byte 64) device sampler))
  (host-vk-destroy-sampler device sampler 0))

(defun vk-destroy-image-view (device view)
  (declare (type (unsigned-byte 64) device view))
  (host-vk-destroy-image-view device view 0))
