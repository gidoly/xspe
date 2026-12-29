;;;; vkhook.lisp - what the shared replay layer asks of its host GPU, as Vulkan's calls.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; src/core/gfx/pairtab.lisp and src/core/gfx/replay.lisp name no host: they ask through the RH-* forms. Each host
;;;; defines them all, as macros, so a form costs what the call under it does.
;;; BY HAND (#4373): a host's forms, one macro each. Wanted: each form from the description of the host's calls.

(in-package :present)

;;; ---- the upload space ----

(defmacro rh-put32 (at v) `(host-vkp-put32 ,at ,v))
(defmacro rh-put-guest (at ea bytes swap) `(host-vkp-put-guest ,at ,ea ,bytes ,swap))
(defmacro rh-put-guest-strided (at ea count stride bytes step swap)
  `(host-vkp-put-guest-strided ,at ,ea ,count ,stride ,bytes ,step ,swap))
(defmacro rh-put-constants (at words bytes) `(host-vkp-put-constants ,at ,words ,bytes))
(defmacro rh-put-indices (at ea count wide restart restart-index)
  "the guest's COUNT indices as u32 at AT -> the largest, the smallest in the high word; all ones when they do not fit"
  `(host-vkp-put-indices ,at ,ea ,count ,wide ,restart ,restart-index))
(defmacro rh-put-quad-indices (at quads first) `(host-vkp-put-quad-indices ,at ,quads ,first))

;;; ---- images, views, samplers, modules ----

(defmacro rh-texture (w h d layers levels format flags) `(host-vkp-texture ,w ,h ,d ,layers ,levels ,format ,flags))
(defmacro rh-texture-copy (image level layer w h d at) `(host-vkp-texture-copy ,image ,level ,layer ,w ,h ,d ,at))
(defmacro rh-image-use (image use) `(host-vkp-image-use ,image ,use))
(defmacro rh-image-free (image) `(host-vkp-image-free ,image))
(defmacro rh-sampled-image (p g image self)
  "make target IMAGE readable by a draw of G, SELF when the draw renders to it -> the image to read"
  (declare (ignore g))
  `(progn (if ,self (setf (pr-want-read ,p) 1) (present-sample-image ,p ,image)) ,image))
(defmacro rh-image-gen (image) "how often IMAGE's number was given to a new image" `(host-vkp-image-gen ,image))
(defmacro rh-image-copy (src dst level layer w h) `(host-vkp-image-blit ,src ,dst ,level ,layer ,w ,h))
(defmacro rh-view-cap () 2048)
(defmacro rh-view-make (p image format view-type swizzle aspect levels layers &optional (storage 0))
  `(prog1 (if (/= ,storage 0)
              (vk-emit-image-view *present-arena* (pr-device ,p) (host-vkp-image-handle ,image)
                                  ,format ,view-type ,swizzle ,aspect ,levels ,layers
                                  (vk-value VK_IMAGE_USAGE_STORAGE_BIT))
              (vk-emit-image-view *present-arena* (pr-device ,p) (host-vkp-image-handle ,image)
                                  ,format ,view-type ,swizzle ,aspect ,levels ,layers))
     (vka-reset *present-arena*)))
(defmacro rh-view-free (p view) `(vk-destroy-image-view (pr-device ,p) ,view))
(defmacro rh-sampler-make (p g u)
  `(prog1 (vk-emit-sampler *present-arena* (pr-device ,p) ,g ,u) (vka-reset *present-arena*)))
(defmacro rh-sampler-free (p sampler) `(vk-destroy-sampler (pr-device ,p) ,sampler))
(defmacro rh-module-free (device module) `(host-vk-destroy-shader-module ,device ,module 0))
(defmacro rh-pipeline-free (p pipeline) `(host-vk-destroy-pipeline (pr-device ,p) ,pipeline 0))

(defmacro rh-layout (use)
  "how a draw reads a texture for USE: :SAMPLED, :DEPTH (a depth target), :SELF (the target it draws to)"
  (ecase use
    (:sampled `(vk-value VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL))
    (:depth `(vk-value VK_IMAGE_LAYOUT_DEPTH_STENCIL_READ_ONLY_OPTIMAL))
    (:self `(vk-value VK_IMAGE_LAYOUT_GENERAL))))
(defmacro rh-view-type (kind) `(present-tex-view-type ,kind))
(defmacro rh-view-2d () `(vk-value VK_IMAGE_VIEW_TYPE_2D))
(defmacro rh-view-cube () `(vk-value VK_IMAGE_VIEW_TYPE_CUBE))
(defmacro rh-aspect (depth stencil) `(present-tex-aspect ,depth ,stencil))

;;; ---- formats: a guest format's plan on this host (src/lib/texfmt) ----

(defmacro rh-format-of (code use) `(vk-format-of ,code ,use))
(defmacro rh-format-transform (code use) `(vk-format-transform ,code ,use))
(defmacro rh-format-host-bytes (code use) `(vk-format-host-bytes ,code ,use))
(defmacro rh-texture-channel (code c) `(vk-texture-channel ,code ,c))
(defmacro rh-srgb-format (format) `(vk-srgb-format ,format))
(defmacro rh-depth-format-p (format) `(vk-depth-format-p ,format))
(defmacro rh-surface-format (code) `(present-surface-vk-format ,code))
(defmacro rh-rtt-view-format (surface-format code) `(present-vkgfx-rtt-view-format ,surface-format ,code))
(defmacro rh-dummy-depth-format () `(vk-value VK_FORMAT_D16_UNORM))
(defmacro rh-rgba8-format () `(vk-value VK_FORMAT_R8G8B8A8_UNORM))
(defmacro rh-vec4-vertex-format () `(vk-value VK_FORMAT_R32G32B32A32_SFLOAT))
(defmacro rh-convert-be (use code src dst n gbytes hbytes) `(present-vk-convert-be ,use ,code ,src ,dst ,n ,gbytes ,hbytes))

;;; ---- a block format the device lacks, decoded by a compute shader ----

(defmacro rh-decode-kind (code) "the decoder of CODE, 0 when the device samples it" `(present-vkgfx-bc-codec ,code))
(defmacro rh-decode-format (code) `(present-tex-decode-format ,code))
(defmacro rh-decode-bytes (code) `(present-tex-decode-bytes ,code))
(defmacro rh-decode-slice-bytes (kind out-bpp w h) `(present-tex-dec-slice-bytes ,kind ,out-bpp ,w ,h))
(defmacro rh-decode-astc-p (kind) `(= ,kind +texdec-astc+))
(defmacro rh-decode-reserve (p src-bytes out-bytes) `(detile-reserve ,p ,src-bytes ,out-bytes))
(defmacro rh-decode-dst () `*detile-dst*)
(defmacro rh-decode-slices (&rest args) `(present-vk-tex-decode-slices ,@args))

;;; ---- clip space, the context ----

(defmacro rh-clip-y (y) "a clip-space Y scale or offset, given for Y down, as the host's clip space has it" y)
(defmacro rh-ctx () "the replay state, a REPLAY" `*vkgfx*)
