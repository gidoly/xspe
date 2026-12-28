;;;; sampler.lisp - Metal samplers, texture views, and MTL4ArgumentTable binding emission.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Builds MtlSamplerDesc from element I of the abstract SAMPLER group,
;;;; MtlTextureViewDesc with MTLTextureSwizzleChannels, and binds sampled
;;;; textures/samplers through MTL4ArgumentTable and setArgumentTable:atStages:.

(in-package :isa.mtl)

(defun mtl-address-mode (mode)
  "the MTLSamplerAddressMode of a canonical address-mode"
  (declare (type u8 mode))
  (cond ((= mode (gfx-code address-mode clamp)) (mtl-value MTLSamplerAddressModeClampToEdge))
        ((or (= mode (gfx-code address-mode mirror-once-clamp))
             (= mode (gfx-code address-mode mirror-once-clamp-to-border))
             (= mode (gfx-code address-mode mirror-clamp-to-edge)))
         (mtl-value MTLSamplerAddressModeMirrorClampToEdge))
        (t (gfx->mtl address-mode mode (mtl-value MTLSamplerAddressModeClampToEdge)))))

(defun mtl-border-color (gfx i)
  "the nearest of Metal's three MTLSamplerBorderColor constants"
  (declare (type gfx gfx) (type u8 i))
  (cond ((< (gs sampler i border-a) 0.5) (mtl-value MTLSamplerBorderColorTransparentBlack))
        ((< (+ (gs sampler i border-r) (gs sampler i border-g) (gs sampler i border-b)) 1.5)
         (mtl-value MTLSamplerBorderColorOpaqueBlack))
        (t (mtl-value MTLSamplerBorderColorOpaqueWhite))))

(defun mtl-filter (f)
  (declare (type u8 f))
  (if (= f (gfx-code filter nearest))
      (mtl-value MTLSamplerMinMagFilterNearest)
      (mtl-value MTLSamplerMinMagFilterLinear)))

(defun mtl-border-p (gfx i)
  (declare (type gfx gfx) (type u8 i))
  (or (= (gs sampler i address-u) (gfx-code address-mode clamp-to-border))
      (= (gs sampler i address-v) (gfx-code address-mode clamp-to-border))
      (= (gs sampler i address-w) (gfx-code address-mode clamp-to-border))))

(defun mtl-emit-sampler (a device gfx i)
  "create an MTLSamplerState from element I of SAMPLER in GFX"
  (declare (type mtl-arena a) (type (unsigned-byte 64) device) (type gfx gfx) (type u8 i))
  (let* ((desc (mtl-alloc a MtlSamplerDesc))
         (none (= (gs sampler i mipmap-mode) (gfx-code mipmap-mode none)))
         (aniso (and (> (gs sampler i anisotropy) 1.0)
                     (/= (gs sampler i min-filter) (gfx-code filter nearest))))
         (max-aniso (if aniso
                        (min (max 1 (truncate (gs sampler i anisotropy))) 16)
                        1)))
    (when (= (mtla-overflow a) 1)
      (return-from mtl-emit-sampler 0))
    (mtl-set a MtlSamplerDesc desc
             :min-filter (mtl-filter (gs sampler i min-filter))
             :mag-filter (mtl-filter (gs sampler i mag-filter))
             :mip-filter (if (= (gs sampler i mipmap-mode) (gfx-code mipmap-mode linear))
                             (mtl-value MTLSamplerMipFilterLinear)
                             (if none
                                 (mtl-value MTLSamplerMipFilterNotMipmapped)
                                 (mtl-value MTLSamplerMipFilterNearest)))
             :max-anisotropy max-aniso
             :s-address-mode (mtl-address-mode (gs sampler i address-u))
             :t-address-mode (mtl-address-mode (gs sampler i address-v))
             :r-address-mode (mtl-address-mode (gs sampler i address-w))
             :border-color (if (mtl-border-p gfx i)
                               (mtl-border-color gfx i)
                               (mtl-value MTLSamplerBorderColorTransparentBlack))
             :normalized-coordinates 1
             :lod-min-clamp (if none 0.0 (gs sampler i min-lod))
             :lod-max-clamp (if none 0.25 (max (gs sampler i min-lod) (gs sampler i max-lod)))
             :lod-bias (gs sampler i lod-bias)
             :compare-function (if (= (gs sampler i compare-enable) 1)
                                   (gfx->mtl compare-op (gs sampler i compare))
                                   (mtl-value MTLCompareFunctionNever))
             :compare-enabled (gs sampler i compare-enable)
             :support-argument-buffers (if (mtl-feature argument-buffers-tier2) 1 0))
    (host-mtl-device-new-sampler-state-with-descriptor device desc)))

(defun mtl-emit-texture-view (a device texture format tex-type swizzle levels layers)
  "create a Metal texture view with packed canonical swizzle (R in low byte) and GPU-private storage"
  (declare (type mtl-arena a) (type (unsigned-byte 64) device texture)
           (type (unsigned-byte 32) format tex-type swizzle levels layers))
  (let ((desc (mtl-alloc a MtlTextureViewDesc)))
    (when (= (mtla-overflow a) 1)
      (return-from mtl-emit-texture-view 0))
    (mtl-set a MtlTextureViewDesc desc
             :texture texture
             :pixel-format format
             :texture-type tex-type
             :base-mip-level 0
             :level-count levels
             :base-array-layer 0
             :layer-count layers
             :swizzle.red (gfx->mtl component-swizzle (ldb (byte 8 0) swizzle))
             :swizzle.green (gfx->mtl component-swizzle (ldb (byte 8 8) swizzle))
             :swizzle.blue (gfx->mtl component-swizzle (ldb (byte 8 16) swizzle))
             :swizzle.alpha (gfx->mtl component-swizzle (ldb (byte 8 24) swizzle))
             :storage-mode (mtl-storage-mode-for-usage :gpu-only))
    (host-mtl-device-new-texture-with-descriptor device desc)))

(defun mtl-emit-argument-table-entries (a table mask textures samplers)
  "populate MTL4ArgumentTable TABLE for active texture/sampler bindings in MASK"
  (declare (type mtl-arena a) (type (unsigned-byte 64) table)
           (type (unsigned-byte 32) mask)
           (type (simple-array (unsigned-byte 64) (32)) textures samplers)
           (ignorable a))
  ;; Direct MTL4ArgumentTable bindings stay within 0..15 (maxSamplerStateBindCount = 16).
  (dotimes (b 16)
    (when (logbitp b mask)
      (host-mtl-4-argument-table-set-texture-at-index table (host-mtl-resource-gpu-id (aref textures b)) b)
      (host-mtl-4-argument-table-set-sampler-state-at-index table (host-mtl-resource-gpu-id (aref samplers b)) b)))
  nil)

(defun mtl-emit-argument-table (a enc table mask textures samplers stages)
  "populate MTL4ArgumentTable TABLE for active texture/sampler bindings in MASK and bind to STAGES"
  (declare (type mtl-arena a) (type (unsigned-byte 64) enc table)
           (type (unsigned-byte 32) mask stages)
           (type (simple-array (unsigned-byte 64) (32)) textures samplers))
  (mtl-emit-argument-table-entries a table mask textures samplers)
  (host-mtl-4-render-command-encoder-set-argument-table-at-stages enc table stages))
