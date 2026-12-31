;;;; texture.lisp - the rest of NVNtextureBuilder, NVNtexture, NVNtextureView and NVNtexturePool.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/gpu/nvn/nvn_object.c, nvn_tex.c, nvn_tic.c and nvn_tic_format.inc ([SCARLETNX]).
;;;; nvn_tic.c is ported from deko3d (source/maxwell/tic_generate.cpp, format_traits.inc), whose notice follows:
;;;;
;;;;   Copyright (C) 2018-2020 fincs
;;;;
;;;;   This software is provided 'as-is', without any express or implied
;;;;   warranty.  In no event will the authors be held liable for any
;;;;   damages arising from the use of this software.
;;;;
;;;;   Permission is granted to anyone to use this software for any
;;;;   purpose, including commercial applications, and to alter it and
;;;;   redistribute it freely, subject to the following restrictions:
;;;;
;;;;   1. The origin of this software must not be misrepresented; you
;;;;      must not claim that you wrote the original software. If you use
;;;;      this software in a product, an acknowledgment in the product
;;;;      documentation would be appreciated but is not required.
;;;;   2. Altered source versions must be plainly marked as such, and
;;;;      must not be misrepresented as being the original software.
;;;;   3. This notice may not be removed or altered from any source
;;;;      distribution.
;;;;
;;;; Altered: deko3d's C++ as ScarletNX's C, then as Lisp over the texture layout of mem.lisp.
;;;;
;;;; mem.lisp keeps a texture as level 0 of a block linear (or pitch) surface,
;;;; its block height nvn-tex-block-height-log2's, or the packaged layout's.
;;;; The texture header (TIC) that RegisterTexture writes describes that
;;;; surface, as ScarletNX's nvn_tic_encode does with that block height:
;;;; the TIC entries are 32 bytes each, at their ID in the texture pool's
;;;; memory, where src/dev/gpu/nvgpu/tic.lisp reads them. The driver's API
;;;; version is not known here: each answer is ScarletNX's for API 0
;;;; (a depth format as API 55 describes it, NvRm colors of 55.12).

(in-package :sys.nx.nvn)

;;; ---- the formats -------------------------------------------------------------------------------------------

(defun nvn-tic-format (fmt)
  "NVNformat -> its TIC format word in bits 0-31 (deko3d's traits: components, types and the channels), with an
   integer one in bit 32, sRGB in bit 33 and depth or stencil in bit 34; 0 for a format with no descriptor"
  (declare (type (unsigned-byte 32) fmt))
  (case fmt
    (#x01 #x7012491D) ; R8
    (#x02 #x7011249D) ; R8SN
    (#x03 #x16014921D) ; R8UI
    (#x04 #x160136D9D) ; R8I
    (#x05 #x7017FF9B) ; R16F
    (#x06 #x7012491B) ; R16
    (#x07 #x7011249B) ; R16SN
    (#x08 #x16014921B) ; R16UI
    (#x09 #x160136D9B) ; R16I
    (#x0A #x7017FF8F) ; R32F
    (#x0B #x16014920F) ; R32UI
    (#x0C #x160136D8F) ; R32I
    (#x0D #x70D24918) ; RG8
    (#x0E #x70D12498) ; RG8SN
    (#x0F #x160D49218) ; RG8UI
    (#x10 #x160D36D98) ; RG8I
    (#x11 #x70D7FF8C) ; RG16F
    (#x12 #x70D2490C) ; RG16
    (#x13 #x70D1248C) ; RG16SN
    (#x14 #x160D4920C) ; RG16UI
    (#x15 #x160D36D8C) ; RG16I
    (#x16 #x70D7FF84) ; RG32F
    (#x17 #x160D49204) ; RG32UI
    (#x18 #x160D36D84) ; RG32I
    (#x22 #x78D7FF82) ; RGB32F
    (#x23 #x168D49202) ; RGB32UI
    (#x24 #x168D36D82) ; RGB32I
    (#x25 #x58D24908) ; RGBA8
    (#x26 #x58D12488) ; RGBA8SN
    (#x27 #x158D49208) ; RGBA8UI
    (#x28 #x158D36D88) ; RGBA8I
    (#x29 #x58D7FF83) ; RGBA16F
    (#x2A #x58D24903) ; RGBA16
    (#x2B #x58D12483) ; RGBA16SN
    (#x2C #x158D49203) ; RGBA16UI
    (#x2D #x158D36D83) ; RGBA16I
    (#x2E #x58D7FF81) ; RGBA32F
    (#x2F #x158D49201) ; RGBA32UI
    (#x30 #x158D36D81) ; RGBA32I
    (#x31 #x46014921D) ; STENCIL8
    (#x32 #x476DA493A) ; DEPTH16
    (#x33 #x476DA4A29) ; DEPTH24
    (#x34 #x47497FFAF) ; DEPTH32F
    (#x35 #x476DA4A29) ; DEPTH24_STENCIL8
    (#x36 #x4749253B0) ; DEPTH32F_STENCIL8
    (#x37 #x278D24908) ; RGBX8_SRGB
    (#x38 #x258D24908) ; RGBA8_SRGB
    (#x39 #x58D24912) ; RGBA4
    (#x3A #x78D24914) ; RGB5
    (#x3B #x58D24914) ; RGB5A1
    (#x3C #x78D24915) ; RGB565
    (#x3D #x58D24909) ; RGB10A2
    (#x3E #x158D49209) ; RGB10A2UI
    (#x3F #x78D7FFA1) ; R11G11B10F
    (#x40 #x78D7FFA0) ; RGB9E5F
    (#x41 #x78D24924) ; RGB_DXT1
    (#x42 #x58D24924) ; RGBA_DXT1
    (#x43 #x58D24925) ; RGBA_DXT3
    (#x44 #x58D24926) ; RGBA_DXT5
    (#x45 #x278D24924) ; RGB_DXT1_SRGB
    (#x46 #x258D24924) ; RGBA_DXT1_SRGB
    (#x47 #x258D24925) ; RGBA_DXT3_SRGB
    (#x48 #x258D24926) ; RGBA_DXT5_SRGB
    (#x49 #x70124927) ; RGTC1_UNORM
    (#x4A #x701124A7) ; RGTC1_SNORM
    (#x4B #x70D24928) ; RGTC2_UNORM
    (#x4C #x70D124A8) ; RGTC2_SNORM
    (#x4D #x58D24917) ; BPTC_UNORM
    (#x4E #x258D24917) ; BPTC_UNORM_SRGB
    (#x4F #x78D7FF90) ; BPTC_SFLOAT
    (#x50 #x78D7FF91) ; BPTC_UFLOAT
    (#x6D #x78D24908) ; RGBX8
    (#x6E #x78D12488) ; RGBX8SN
    (#x6F #x168D49208) ; RGBX8UI
    (#x70 #x168D36D88) ; RGBX8I
    (#x71 #x78D7FF83) ; RGBX16F
    (#x72 #x78D24903) ; RGBX16
    (#x73 #x78D12483) ; RGBX16SN
    (#x74 #x168D49203) ; RGBX16UI
    (#x75 #x168D36D83) ; RGBX16I
    (#x76 #x78D7FF81) ; RGBX32F
    (#x77 #x168D49201) ; RGBX32UI
    (#x78 #x168D36D81) ; RGBX32I
    (#x79 #x58D24940) ; RGBA_ASTC_4x4
    (#x7A #x58D24950) ; RGBA_ASTC_5x4
    (#x7B #x58D24941) ; RGBA_ASTC_5x5
    (#x7C #x58D24951) ; RGBA_ASTC_6x5
    (#x7D #x58D24942) ; RGBA_ASTC_6x6
    (#x7E #x58D24955) ; RGBA_ASTC_8x5
    (#x7F #x58D24952) ; RGBA_ASTC_8x6
    (#x80 #x58D24944) ; RGBA_ASTC_8x8
    (#x81 #x58D24956) ; RGBA_ASTC_10x5
    (#x82 #x58D24957) ; RGBA_ASTC_10x6
    (#x83 #x58D24953) ; RGBA_ASTC_10x8
    (#x84 #x58D24945) ; RGBA_ASTC_10x10
    (#x85 #x58D24954) ; RGBA_ASTC_12x10
    (#x86 #x58D24946) ; RGBA_ASTC_12x12
    (#x87 #x258D24940) ; RGBA_ASTC_4x4_SRGB
    (#x88 #x258D24950) ; RGBA_ASTC_5x4_SRGB
    (#x89 #x258D24941) ; RGBA_ASTC_5x5_SRGB
    (#x8A #x258D24951) ; RGBA_ASTC_6x5_SRGB
    (#x8B #x258D24942) ; RGBA_ASTC_6x6_SRGB
    (#x8C #x258D24955) ; RGBA_ASTC_8x5_SRGB
    (#x8D #x258D24952) ; RGBA_ASTC_8x6_SRGB
    (#x8E #x258D24944) ; RGBA_ASTC_8x8_SRGB
    (#x8F #x258D24956) ; RGBA_ASTC_10x5_SRGB
    (#x90 #x258D24957) ; RGBA_ASTC_10x6_SRGB
    (#x91 #x258D24953) ; RGBA_ASTC_10x8_SRGB
    (#x92 #x258D24945) ; RGBA_ASTC_10x10_SRGB
    (#x93 #x258D24954) ; RGBA_ASTC_12x10_SRGB
    (#x94 #x258D24946) ; RGBA_ASTC_12x12_SRGB
    (#x95 #x74E24915) ; BGR565
    (#x96 #x74E24914) ; BGR5
    (#x97 #x54E24914) ; BGR5A1
    (#x98 #x272A4913) ; A1BGR5
    (#x99 #x74E24908) ; BGRX8
    (#x9A #x54E24908) ; BGRA8
    (#x9B #x274E24908) ; BGRX8_SRGB
    (#x9C #x254E24908) ; BGRA8_SRGB
    (otherwise 0)))

(defun nvn-tex-compressed-p (fmt)
  "1 for a block compressed NVNformat (the DXT, RGTC and BPTC formats, ASTC)"
  (declare (type (unsigned-byte 32) fmt))
  (if (or (and (>= fmt #x41) (<= fmt #x50)) (and (>= fmt #x79) (<= fmt #x94))) 1 0))

(defun nvn-tex-block-bytes (fmt)
  "the bytes of one block of NVNformat FMT: a compressed format's block, else a texel's (nvn-fmt-bpp)"
  (declare (type (unsigned-byte 32) fmt))
  (cond ((or (= fmt #x41) (= fmt #x42) (= fmt #x45) (= fmt #x46) (= fmt #x49) (= fmt #x4A)) 8)
        ((= (nvn-tex-compressed-p fmt) 1) 16)
        (t (nvn-fmt-bpp fmt))))

(defun nvn-tex-block-wh (fmt)
  "the texels of a block of NVNformat FMT: width in bits 0-7, height in bits 8-15 (ASTC's from its name, 4x4 for
   the other compressed formats, 1x1 else)"
  (declare (type (unsigned-byte 32) fmt))
  (let ((a (if (>= fmt #x87) (- fmt 14) fmt)))
    (declare (type (unsigned-byte 32) a))
    (cond ((and (>= fmt #x79) (<= fmt #x94))
           (case a
             (#x79 #x0404) (#x7A #x0405) (#x7B #x0505) (#x7C #x0506) (#x7D #x0606) (#x7E #x0508) (#x7F #x0608)
             (#x80 #x0808) (#x81 #x050A) (#x82 #x060A) (#x83 #x080A) (#x84 #x0A0A) (#x85 #x0A0C) (otherwise #x0C0C)))
          ((= (nvn-tex-compressed-p fmt) 1) #x0404)
          (t #x0101))))

;;; ---- the texture's description, as the builder and the texture keep it -------------------------------------

(defun nvn-tex-swizzle-of (sw)
  "the channels SetSwizzle gave (r | g << 3 | b << 6 | a << 9), R G B A when it gave none"
  (declare (type (unsigned-byte 32) sw))
  (if (/= (logand sw +nvn-tex-swizzle-set+) 0) sw (logior 2 (ash 3 3) (ash 4 6) (ash 5 9))))

(defun nvn-tex-put-swizzle (sw r g b a)
  (declare (type (unsigned-byte 32) sw) (type (unsigned-byte 64) r g b a))
  (let ((w (nvn-tex-swizzle-of sw)))
    (declare (type (unsigned-byte 32) w))
    (when (/= r 0) (nw32 r (ldb (byte 3 0) w)))
    (when (/= g 0) (nw32 g (ldb (byte 3 3) w)))
    (when (/= b 0) (nw32 b (ldb (byte 3 6) w)))
    (when (/= a 0) (nw32 a (ldb (byte 3 9) w))))
  nil)

(defun nvn-tex-kind (fmt flags target samples)
  "the GMMU page kind of a texture, as the game's driver chooses it (ScarletNX's kind_of): 0 for a buffer or a
   pitch texture, a depth kind for a depth or stencil format, a compression kind for a COMPRESSIBLE color format of
   one-texel blocks of 4 bytes or more, else #xFE"
  (declare (type (unsigned-byte 32) fmt flags target samples))
  (let ((comp (/= (logand flags #x08) 0))
        (step (cond ((>= samples 8) 3) ((>= samples 4) 2) ((>= samples 2) 1) (t 0)))
        (bpb (nvn-tex-block-bytes fmt)))
    (declare (type (unsigned-byte 32) step bpb))
    (cond ((or (= target #xA) (= (nvn-tex-linear-p flags) 1)) 0)
          ((= fmt #x31) (if comp #x2B #x2A))
          ((= fmt #x32) (if comp (+ #x07 step) #x01))
          ((or (= fmt #x33) (= fmt #x35)) (if comp (+ #x51 step) #x46))
          ((= fmt #x34) (if comp (+ #x86 step) #x7B))
          ((= fmt #x36) (if comp (+ #xCE step) #xC3))
          ((or (not comp) (= (nvn-tex-compressed-p fmt) 1) (< bpb 4)) #xFE)
          ((>= bpb 16) (case step (0 #xF5) (1 #xF7) (2 #xF9) (otherwise #xFB)))
          ((>= bpb 8) (case step (0 #xE9) (1 #xCD) (2 #xEE) (otherwise #xF3)))
          (t (case step (0 #xDB) (1 #xCC) (2 #xE0) (otherwise #xE5))))))

(defun nvn-tex-raw-storage-class (fmt flags)
  "NVNrawStorageClass: LINEAR 1 for a pitch texture, else none 0 for no format, S8_Z16 3, ZF24S8 4, ZF32_X24S8 5,
   and COLOR_AND_ZF32 2 for the rest"
  (declare (type (unsigned-byte 32) fmt flags))
  (cond ((= (nvn-tex-linear-p flags) 1) 1)
        ((= fmt 0) 0)
        ((or (= fmt #x31) (= fmt #x32)) 3)
        ((or (= fmt #x33) (= fmt #x35)) 4)
        ((= fmt #x36) 5)
        (t 2)))

(defun nvn-tex-zcull-size (fmt flags w h d)
  "the size of a depth texture's ZCull save area: #x20 bytes a 32x32 tile of each layer and #xE0 of headers, 0 for
   a format with no depth bits (or no stencil bits with ZCULL_SUPPORT_STENCIL)"
  (declare (type (unsigned-byte 32) fmt flags w h d))
  (if (or (and (>= fmt #x32) (<= fmt #x36))
          (and (or (= fmt #x31) (= fmt #x35) (= fmt #x36)) (/= (logand flags #x400) 0)))
      (let* ((aw (logand (+ w 31) (lognot 31)))
             (ah (logand (+ h 31) (lognot 31)))
             (n (ash (+ (* aw ah) #x3FF) -10)))
        (declare (type (unsigned-byte 64) aw ah n))
        (+ (* #x20 n (max 1 d)) #x20 #xC0))
      0))

(defun nvn-tex-sparse-tile-layout (fmt flags target w h d levels out)
  "a sparse texture's tile (the texels of a 64 KiB page) and the levels at least a tile in each direction, as four
   i32 at OUT; all 0 for a texture that is not sparse, or a target or format that cannot be"
  (declare (type (unsigned-byte 32) fmt flags target w h d levels) (type (unsigned-byte 64) out))
  (let* ((bpb (nvn-tex-block-bytes fmt))
         (k (case bpb (1 0) (2 1) (4 2) (8 3) (16 4) (otherwise 5)))
         (is3d (= target +nvn-tex-target-3d+))
         (ok (and (/= (logand flags #x20) 0) (= (nvn-tex-linear-p flags) 0) (< k 5)
                  (or is3d (= target 1) (= target 4) (= target 8) (= target 9)))))
    (declare (type (unsigned-byte 32) bpb k))
    (dotimes (i 4) (nw32 (+ out (* 4 i)) 0))
    (when ok
      (let* ((bwh (nvn-tex-block-wh fmt))
             (tx (* (if is3d (case k (0 64) (1 32) (2 32) (3 32) (otherwise 16)) (case k (0 256) (1 256) (2 128) (3 128) (otherwise 64))) (ldb (byte 8 0) bwh)))
             (ty (* (if is3d (case k (0 32) (1 32) (2 32) (otherwise 16)) (case k (0 256) (1 128) (2 128) (otherwise 64))) (ldb (byte 8 8) bwh)))
             (tz (if is3d (case k (0 32) (1 32) (otherwise 16)) 1))
             (level 0))
        (declare (type (unsigned-byte 32) bwh tx ty tz level))
        (loop while (and (< level levels)
                         (>= (ash w (- level)) tx) (>= (ash h (- level)) ty)
                         (>= (if is3d (ash d (- level)) 1) tz))
              do (setq level (+ level 1)))
        (nw32 out level)
        (nw32 (+ out 4) tx)
        (nw32 (+ out 8) ty)
        (nw32 (+ out 12) tz))))
  nil)

;;; ---- the layout of mem.lisp: a texture's block height, its layers and levels -------------------------------

(defun nvn-tex-pitch (fmt flags stride w)
  "a pitch texture's row bytes: the stride, else the row aligned to 32 (128 for LINEAR_RENDER_TARGET)"
  (declare (type (unsigned-byte 32) fmt flags stride w))
  (if (> stride 0)
      stride
      (let* ((bw (ldb (byte 8 0) (nvn-tex-block-wh fmt)))
             (al (if (/= (logand flags +nvn-tex-flag-linear-rt+) 0) 128 32))
             (row (* (nvn-tex-block-bytes fmt) (floor (+ w bw -1) bw))))
        (declare (type (unsigned-byte 32) bw al row))
        (logand (+ row al -1) (lognot (- al 1))))))

(defun nvn-tex-view-offset (fmt flags stride bits w h v &optional (depth 1) is-3d-p (levels 1))
  "where view V's first level and layer start in the storage (ScarletNX's view_offset); 0 for no view"
  (declare (type (unsigned-byte 32) fmt flags stride bits w h depth levels) (type (unsigned-byte 64) v))
  (if (= v 0)
      0
      (let* ((vs (nr8 v))
             (lvl (if (logbitp 0 vs) (nr8 (+ v 2)) 0))
             (lay (if (logbitp 1 vs) (nr16 (+ v 6)) 0)))
        (declare (type (unsigned-byte 8) vs) (type (unsigned-byte 32) lvl lay))
        (if (or is-3d-p (> depth 1))
            (nvn-tex-3d-slice-offset fmt flags stride bits w h depth lvl lay)
            (+ (if (> lvl 0) (nvn-tex-level-offset fmt flags bits w h lvl) 0)
               (if (> lay 0) (* lay (nvn-tex-layer-size fmt flags stride bits w h levels)) 0))))))

;;; ---- NVNtextureBuilder -------------------------------------------------------------------------------------

(defun nvn-texture-builder-set-size-1d (b w)
  "the width, and height and depth 1, as the driver stores the three"
  (declare (type (unsigned-byte 64) b) (type (unsigned-byte 32) w))
  (nw32 (+ b +texb-width+) w)
  (nw32 (+ b +texb-height+) 1)
  (nw32 (+ b +texb-depth+) 1)
  nil)

(defun nvn-texture-builder-set-swizzle (b r g bl a)
  (declare (type (unsigned-byte 64) b) (type (unsigned-byte 32) r g bl a))
  (nw16 (+ b +texb-swizzle+) (logior +nvn-tex-swizzle-set+ (logand r 7) (ash (logand g 7) 3) (ash (logand bl 7) 6)
                                     (ash (logand a 7) 9)))
  nil)

(defun nvn-texture-builder-set-depth-stencil-mode (b mode)
  "STENCIL (1): the texture reads its storage's stencil; any other mode its depth"
  (declare (type (unsigned-byte 64) b) (type (unsigned-byte 32) mode))
  (let ((bits (nr8 (+ b +texb-bits+))))
    (declare (type (unsigned-byte 8) bits))
    (nw8 (+ b +texb-bits+) (if (= mode 1) (logior bits +nvn-tex-stencil+) (logand bits (lognot +nvn-tex-stencil+)))))
  nil)

(defun nvn-texture-builder-set-packaged-texture-layout (b layout)
  "the 8 bytes of a packaged layout (none for 0): bits 0-3 of byte 0 are the block height's log2, which the storage
   size and the header then take"
  (declare (type (unsigned-byte 64) b layout))
  (let ((bits (logand (nr8 (+ b +texb-bits+)) (lognot (logior +nvn-tex-has-layout+ +nvn-tex-block-h+)))))
    (declare (type (unsigned-byte 8) bits))
    (nw64 (+ b +texb-layout+) 0)
    (when (/= layout 0)
      (nw64 (+ b +texb-layout+) (nr64 layout))
      (setq bits (logior bits +nvn-tex-has-layout+ (logand (+ (logand (nr8 layout) #xF) 1) +nvn-tex-block-h+))))
    (nw8 (+ b +texb-bits+) bits))
  nil)

(defun nvn-texture-builder-get-packaged-texture-layout (b out)
  "whether SetPackagedTextureLayout gave a layout, and its first 12 bits at OUT (4 bytes)"
  (declare (type (unsigned-byte 64) b out))
  (let ((has (/= (logand (nr8 (+ b +texb-bits+)) +nvn-tex-has-layout+) 0)))
    (nw32 out (if has (logand (nr16 (+ b +texb-layout+)) #xFFF) 0))
    (if has 1 0)))

(defun nvn-texture-copy-packaged (src dst size)
  "copy SIZE bytes of packaged texels from SRC to the storage at DST (nothing when either is 0): bytes already in
   the texture's layout, nothing converted"
  (declare (type (unsigned-byte 64) src dst size))
  (when (and (/= src 0) (/= dst 0))
    (let ((n8 (logand size (lognot 7))))
      (declare (type (unsigned-byte 64) n8))
      (loop for i of-type (unsigned-byte 64) from 0 below n8 by 8 do (nw64 (+ dst i) (nr64 (+ src i))))
      (loop for i of-type (unsigned-byte 64) from n8 below size do (nw8 (+ dst i) (nr8 (+ src i))))))
  nil)

(defun nvn-texture-builder-storage-class (b)
  (declare (type (unsigned-byte 64) b))
  (logior #x100 (nvn-tex-kind (nr32 (+ b +texb-format+)) (nr32 (+ b +texb-flags+)) (nr32 (+ b +texb-target+))
                              (nr32 (+ b +texb-samples+)))))

(defun nvn-texture-builder-get-view-offset (b v)
  (declare (type (unsigned-byte 64) b v))
  (let* ((is-3d (= (nr32 (+ b +texb-target+)) +nvn-tex-target-3d+))
         (d (if is-3d (max 1 (nr32 (+ b +texb-depth+))) 1)))
    (declare (type (unsigned-byte 32) d))
    (nvn-tex-view-offset (nr32 (+ b +texb-format+)) (nr32 (+ b +texb-flags+)) (nr32 (+ b +texb-stride+))
                         (nr8 (+ b +texb-bits+)) (nr32 (+ b +texb-width+)) (nr32 (+ b +texb-height+)) v d is-3d
                         (max 1 (min 15 (nr32 (+ b +texb-levels+)))))))

;;; ---- NVNtexture --------------------------------------------------------------------------------------------

(defun nvn-texture-storage-class (tex)
  (declare (type (unsigned-byte 64) tex))
  (logior #x100 (nvn-tex-kind (nr32 (+ tex +tex-format+)) (nr32 (+ tex +tex-flags+)) (nr32 (+ tex +tex-target+))
                              (nr32 (+ tex +tex-samples+)))))

(defun nvn-texture-get-view-offset (tex v)
  (declare (type (unsigned-byte 64) tex v))
  (let* ((is-3d (= (nr32 (+ tex +tex-target+)) +nvn-tex-target-3d+))
         (d (if is-3d (max 1 (nr32 (+ tex +tex-depth+))) 1)))
    (declare (type (unsigned-byte 32) d))
    (nvn-tex-view-offset (nr32 (+ tex +tex-format+)) (nr32 (+ tex +tex-flags+)) (nr32 (+ tex +tex-stride+))
                         (nr8 (+ tex +tex-bits+)) (nr32 (+ tex +tex-width+)) (nr32 (+ tex +tex-height+)) v d is-3d
                         (max 1 (min 15 (nr32 (+ tex +tex-levels+)))))))

(defun nvn-texture-compare (a b)
  "the same texture: the same description, channels and storage (games register a descriptor again only when the
   two differ)"
  (declare (type (unsigned-byte 64) a b))
  (if (and (let ((same t))
                (loop for o of-type (unsigned-byte 32) from +tex-flags+ below +tex-gpu+ by 4
                      do (when (/= (nr32 (+ a o)) (nr32 (+ b o))) (setq same nil)))
                same)
           (= (nr16 (+ a +tex-swizzle+)) (nr16 (+ b +tex-swizzle+)))
           (= (nr8 (+ a +tex-bits+)) (nr8 (+ b +tex-bits+)))
           (= (nr64 (+ a +tex-gpu+)) (nr64 (+ b +tex-gpu+))))
      1 0))

(defun nvn-texture-texel-at (tex level z x y &optional (eff-fmt 0))
  "the guest address of byte X of block-row Y of layer (or slice) Z of LEVEL of texture TEX"
  (declare (type (unsigned-byte 64) tex) (type (unsigned-byte 32) level z x y eff-fmt))
  (let* ((target (nr32 (+ tex +tex-target+)))
         (tex-fmt (nr32 (+ tex +tex-format+)))
         (fmt (if (/= eff-fmt 0) eff-fmt tex-fmt))
         (bwh (nvn-tex-block-wh fmt))
         (bw (ldb (byte 8 0) bwh))
         (bhp (ldb (byte 8 8) bwh))
         (bpb (nvn-tex-block-bytes fmt))
         (flags (nr32 (+ tex +tex-flags+)))
         (stride (nr32 (+ tex +tex-stride+)))
         (bits (nr8 (+ tex +tex-bits+)))
         (w (max 1 (nr32 (+ tex +tex-width+))))
         (h (if (or (= target +nvn-tex-target-1d+) (= target +nvn-tex-target-1d-array+))
                1
                (max 1 (nr32 (+ tex +tex-height+)))))
         (is-3d (= target +nvn-tex-target-3d+))
         (d (if is-3d (max 1 (nr32 (+ tex +tex-depth+))) 1))
         (base (if is-3d
                   (+ (nr64 (+ tex +tex-memory+)) (nvn-tex-3d-slice-offset tex-fmt flags stride bits w h d level z))
                   (+ (nr64 (+ tex +tex-memory+))
                      (* z (nvn-tex-layer-size tex-fmt flags stride bits w h
                                               (max 1 (min 15 (nr32 (+ tex +tex-levels+))))))))))
    (declare (type (unsigned-byte 32) target tex-fmt fmt bwh bw bhp bpb flags stride bits w h d)
             (type (unsigned-byte 64) base))
    (if (= (nvn-tex-linear-p flags) 1)
        (let* ((uw (max 1 (floor (+ w bw -1) bw))))
          (declare (type (unsigned-byte 32) uw))
          (+ base (* y (if (> stride 0) stride (* uw bpb))) x))
        (let* ((lw (max 1 (ash w (- level))))
               (lh (max 1 (ash h (- level))))
               (ld (max 1 (ash d (- level))))
               (uw (max 1 (floor (+ lw bw -1) bw)))
               (uh (max 1 (floor (+ lh bhp -1) bhp)))
               (uh0 (max 1 (floor (+ h bhp -1) bhp)))
               (lbh (if is-3d 0 (nvn-tex-level-bh bits uh0 uh)))
               (lbd (if is-3d (nvn-tex-level-bd flags d ld) 0)))
          (declare (type (unsigned-byte 32) lw lh ld uw uh uh0 lbh lbd))
          (+ base (if is-3d 0 (nvn-tex-level-offset tex-fmt flags bits w h level 1))
             (mx-bl-offset x y 0 (* uw bpb) uh lbh lbd))))))

(defun nvn-texture-texels (tex v region buf row image write)
  "copy REGION (an NVNcopyRegion: x, y, z, width, height, depth) of TEX through view V between the texture's
   layout and BUF, rows ROW bytes apart and slices IMAGE apart (0: packed): into the texture when WRITE is 1. The
   CPU does it in guest memory, as src/isa/sm53 reads it; negative strides/sizes, overflow, or a texture with no
   storage are left alone (ScarletNX a1d468b7f bounds)"
  (declare (type (unsigned-byte 64) tex v region buf) (type (signed-byte 64) row image)
           (type (unsigned-byte 32) write))
  (let* ((orig-target (nr32 (+ tex +tex-target+)))
         (vs (if (= v 0) 0 (nr8 v)))
         (eff-target (if (logbitp 3 vs) (nr8 (+ v 1)) orig-target))
         (eff-fmt (if (logbitp 2 vs) (nr16 (+ v 4)) (nr32 (+ tex +tex-format+))))
         (bwh (nvn-tex-block-wh eff-fmt))
         (bw (ldb (byte 8 0) bwh))
         (bhp (ldb (byte 8 8) bwh))
         (bpb (nvn-tex-block-bytes eff-fmt))
         (is-1d (or (= orig-target +nvn-tex-target-1d+) (= orig-target +nvn-tex-target-1d-array+)))
         (is-1d-arr (= eff-target +nvn-tex-target-1d-array+))
         (rx (nr32 region))
         (ry (if is-1d 0 (nr32 (+ region 4))))
         (rz (if is-1d-arr (nr32 (+ region 4)) (nr32 (+ region 8))))
         (rw (sext 32 (nr32 (+ region 12))))
         (rh (if is-1d 1 (sext 32 (nr32 (+ region 16)))))
         (rd (if is-1d-arr (sext 32 (nr32 (+ region 16))) (sext 32 (nr32 (+ region 20)))))
         (level (if (logbitp 0 vs) (nr8 (+ v 2)) 0))
         (layer (if (logbitp 1 vs) (nr16 (+ v 6)) 0)))
    (declare (type (unsigned-byte 32) orig-target eff-target eff-fmt bwh bw bhp bpb rx ry rz vs level layer)
             (type (signed-byte 32) rw rh rd))
    (when (and (> bpb 0) (> bw 0) (> bhp 0)
               (>= row 0) (>= image 0) (> rw 0) (> rh 0) (or (not is-1d-arr) (> rd 0))
               (/= (nr64 (+ tex +tex-memory+)) 0)
               (< rw #x10000) (< rh #x10000) (< rd #x10000))
      (let* ((depth (if (> rd 0) rd 1))
             (ux (floor rx bw))
             (uy (floor ry bhp))
             (urw (floor (+ (the (unsigned-byte 32) rw) bw -1) bw))
             (urh (floor (+ (the (unsigned-byte 32) rh) bhp -1) bhp))
             (rh-u (the (unsigned-byte 64) urh))
             (rb (* urw bpb))
             (rs (if (> row 0) (the (unsigned-byte 64) row) rb))
             (slice-limit (floor #x7FFFFFFFFFFFFFFF rh-u)))
        (declare (type (signed-byte 32) depth) (type (unsigned-byte 32) ux uy urw urh rb)
                 (type (unsigned-byte 64) rh-u rs slice-limit))
        (when (<= rs slice-limit)
          (let* ((is (if (> image 0) (the (unsigned-byte 64) image) (* rs rh-u)))
                 (d1 (the (unsigned-byte 64) (- depth 1)))
                 (rows (* rs (the (unsigned-byte 64) (- rh-u 1))))
                 (rem (- #xFFFFFFFFFFFFFFFF rows rb))
                 (gpu (nr64 (+ tex +tex-gpu+)))
                 (sz (nr64 (+ tex +tex-size+))))
            (declare (type (unsigned-byte 64) is d1 rows rem gpu sz))
            (when (or (= d1 0) (<= is (floor rem d1)))
              (when (and (/= gpu 0) (> sz 0))
                (nv-gpu-wait-idle)
                (when (= write 0) (mx-before-read gpu sz)))
              (dotimes (k depth)
                (dotimes (j urh)
                  (let ((at (wrap 64 (+ buf (* k is) (* j rs)))))
                    (declare (type (unsigned-byte 64) at))
                    (dotimes (i rb)
                      (let ((ga (nvn-texture-texel-at tex level (wrap 32 (+ layer rz k)) (wrap 32 (+ (* ux bpb) i))
                                                      (wrap 32 (+ uy j)) eff-fmt)))
                        (declare (type (unsigned-byte 64) ga))
                        (if (= write 1) (nw8 ga (nr8 (+ at i))) (nw8 (+ at i) (nr8 ga))))))))
              (when (and (= write 1) (/= gpu 0) (> sz 0))
                (mx-wrote gpu sz))))))))
  nil)

(defun nvn-nvrm-color-format (fmt nvrm)
  "NvColorFormat code for NVN format FMT and driver column NVRM (0: <=53.312, 1: 53.313..55.14, 2: >=55.15)."
  (declare (type (unsigned-byte 32) fmt nvrm))
  (case nvrm
    (0 (case fmt
         (#x01 #xE09200408) (#x0D #xE08440710) (#x25 #x100532120) (#x37 #x10A532120) (#x38 #x100532120)
         (#x3C #x10A881210) (#x6D #x10A532120) (#x9A #x100D12120) (#x9C #x100D12120) (otherwise 0)))
    (2 (case fmt
         (#x01 #xF12400408) (#x0D #xF10880710) (#x25 #x200A62120) (#x37 #x214A62120) (#x38 #x200A62120)
         (#x3C #x215101210) (#x6D #x214A62120) (#x9A #x201A22120) (#x9C #x201A22120) (otherwise 0)))
    (otherwise
     (case fmt
       (#x01 #xF09200408) (#x0D #xF08440710) (#x25 #x200532120) (#x37 #x20A532120) (#x38 #x200532120)
       (#x3C #x20A881210) (#x6D #x20A532120) (#x9A #x200D12120) (#x9C #x200D12120) (otherwise 0)))))

(defun nvn-texture-get-nv-rm-surface-nvx (tex surface)
  "the NvRmSurface (#x58 bytes) the game's driver fills for TEX, which a movie player hands its decoder: the size,
   the versioned NvColorFormat (<=53.312, 53.313..55.14, >=55.15), the layout (1 pitch, 3 block linear), the pitch,
   the pool's cached nvmap handle and the offset, the kind, the block height, and the size known in bit 63"
  (declare (type (unsigned-byte 64) tex surface))
  (let* ((fmt (nr32 (+ tex +tex-format+)))
         (w (nr32 (+ tex +tex-width+)))
         (h (nr32 (+ tex +tex-height+)))
         (pool (nr64 (+ tex +tex-pool+)))
         (api (if (logbitp 0 *nvn-driver-ver-mask*)
                  (logior (ash (aref *nvn-driver-ver* 0) 16)
                          (if (logbitp 1 *nvn-driver-ver-mask*) (aref *nvn-driver-ver* 1) 0))
                  0))
         (nvrm (cond ((>= api (logior (ash 55 16) 15)) 2)
                     ((and (/= api 0) (< api (logior (ash 53 16) 313))) 0)
                     (t 1)))
         (color (nvn-nvrm-color-format fmt nvrm))
         (bitsz (ldb (byte 8 0) color))
         (linear (= (nvn-tex-linear-p (nr32 (+ tex +tex-flags+))) 1))
         (bh (if linear 0 (nvn-tex-bh (nr8 (+ tex +tex-bits+)) (max 1 h))))
         (pitch (if linear
                    (nr32 (+ tex +tex-stride+))
                    (logand (+ (floor (+ (* w bitsz) 7) 8) 63) (lognot 63))))
         (rows (if linear h (logand (+ h (ash 8 bh) -1) (lognot (- (ash 8 bh) 1)))))
         (size (* pitch rows)))
    (declare (type (unsigned-byte 32) fmt w h api nvrm bitsz bh pitch rows)
             (type (unsigned-byte 64) pool color size))
    (nvn-zero surface #x58)
    (nw32 surface w)
    (nw32 (+ surface 4) h)
    (nw64 (+ surface 8) color)
    (nw32 (+ surface #x10) (if linear 1 3))
    (nw32 (+ surface #x14) pitch)
    (nw32 (+ surface #x18) (if (/= pool 0) (nvn-pool-nvmap pool) 0))
    (nw32 (+ surface #x1C) (wrap 32 (nr64 (+ tex +tex-offset+))))
    (nw32 (+ surface #x20) (if linear 0 #xFE))
    (nw32 (+ surface #x24) bh)
    (nw64 (+ surface #x30) (if (/= size 0) (ash 1 63) 0))
    (nw64 (+ surface #x38) (wrap 32 size)))
  nil)

;;; ---- NVNtextureView (16 bytes: set, target, base level, levels, format u16, min layer u16, layers u16,
;;;      swizzle 4 bytes; set: levels 1, layers 2, format 4, target 8, swizzle #x10, depth-stencil mode #x20 with
;;;      the mode in bits 6-7) ----------------------------------------------------------------------------------

(defun nvn-texture-view-set (v bit)
  (declare (type (unsigned-byte 64) v) (type (unsigned-byte 8) bit))
  (nw8 v (logior (nr8 v) bit))
  nil)

(defun nvn-texture-view-compare (a b)
  "the same view: the same parts set, and each part vs the same"
  (declare (type (unsigned-byte 64) a b))
  (let ((s (nr8 a)))
    (declare (type (unsigned-byte 8) s))
    (if (and (= s (nr8 b))
             (or (not (logbitp 0 s)) (= (nr16 (+ a 2)) (nr16 (+ b 2))))
             (or (not (logbitp 1 s)) (= (nr32 (+ a 6)) (nr32 (+ b 6))))
             (or (not (logbitp 2 s)) (= (nr16 (+ a 4)) (nr16 (+ b 4))))
             (or (not (logbitp 3 s)) (= (nr8 (+ a 1)) (nr8 (+ b 1))))
             (or (not (logbitp 4 s)) (= (nr32 (+ a 10)) (nr32 (+ b 10)))))
        1 0)))

(defun nvn-texture-view-get-swizzle (v r g b a)
  (declare (type (unsigned-byte 64) v r g b a))
  (nw32 r (nr8 (+ v 10)))
  (nw32 g (nr8 (+ v 11)))
  (nw32 b (nr8 (+ v 12)))
  (nw32 a (nr8 (+ v 13)))
  (ldb (byte 1 4) (nr8 v)))

;;; ---- NVNtexturePool: the texture headers ------------------------------------------------------------------

(defun nvn-tex-swz (word sw int)
  "an NVN channel (ZERO, ONE, R, G, B, A) as the header's source: R to A take the channels of WORD (bits 19-30)"
  (declare (type (unsigned-byte 32) word sw int))
  (case sw
    (0 0)
    (1 (if (= int 1) 6 7))
    (2 (ldb (byte 3 19) word))
    (3 (ldb (byte 3 22) word))
    (4 (ldb (byte 3 25) word))
    (5 (ldb (byte 3 28) word))
    (otherwise 0)))

(defun nvn-tex-depth-channels (fmt stencil)
  "the channels the driver gives a depth or stencil format before the game's swizzle (API 55's): depth or stencil
   in R, but in G for the Z24 formats' depth; STENCIL8's in R, integer"
  (declare (type (unsigned-byte 32) fmt stencil))
  (let* ((d24 (if (or (= fmt #x33) (= fmt #x35)) 1 0))
         (s (if (/= d24 stencil) 3 2)))
    (declare (type (unsigned-byte 32) d24 s))
    (if (= fmt #x31)
        (logior (ash 2 19) (ash 6 28))
        (logior (ash s 19) (ash (if (= stencil 1) 6 7) 28)))))

(defun nvn-desc-write (slot gpu-slot o0 o1 o2 o3 o4 o5 o6 o7)
  "if any of the 8 words differs from what SLOT already holds, finish queued GPU work so earlier draws still
   read the old descriptor, write O0..O7 to SLOT, and record a GPU-side write of 32 bytes at GPU-SLOT"
  (declare (type (unsigned-byte 64) slot gpu-slot)
           (type (unsigned-byte 32) o0 o1 o2 o3 o4 o5 o6 o7))
  (when (or (/= (nr32 slot) o0) (/= (nr32 (+ slot 4)) o1)
            (/= (nr32 (+ slot 8)) o2) (/= (nr32 (+ slot 12)) o3)
            (/= (nr32 (+ slot 16)) o4) (/= (nr32 (+ slot 20)) o5)
            (/= (nr32 (+ slot 24)) o6) (/= (nr32 (+ slot 28)) o7))
    (nv-gpu-wait-idle)
    (when (/= *mx-njobs* 0) (nvn-sync-gpu-run))
    (nw32 slot o0)
    (nw32 (+ slot 4) o1)
    (nw32 (+ slot 8) o2)
    (nw32 (+ slot 12) o3)
    (nw32 (+ slot 16) o4)
    (nw32 (+ slot 20) o5)
    (nw32 (+ slot 24) o6)
    (nw32 (+ slot 28) o7)
    (when (/= gpu-slot 0) (mx-wrote gpu-slot 32)))
  nil)

(defun nvn-tic-write (tex v image slot gpu-slot)
  "the 8 words of TEX's header through view V (0: the whole texture) at SLOT/GPU-SLOT, as ScarletNX's nvn_tic_encode:
   1, or 0 (writing 8 zeroes) for a format with no header. IMAGE 1: for shader loads and stores, a cube map as its layers"
  (declare (type (unsigned-byte 64) tex v slot gpu-slot) (type (unsigned-byte 32) image))
  (let* ((vs (if (= v 0) 0 (nr8 v)))
         (fmt (if (logbitp 2 vs) (nr16 (+ v 4)) (nr32 (+ tex +tex-format+))))
         (target (if (logbitp 3 vs) (nr8 (+ v 1)) (nr32 (+ tex +tex-target+))))
         (orig (nr32 (+ tex +tex-target+)))
         (tf (nvn-tic-format fmt))
         (word (ldb (byte 32 0) tf))
         (int (ldb (byte 1 32) tf))
         (srgb (ldb (byte 1 33) tf))
         (depth-p (ldb (byte 1 34) tf))
         (tflags (nr32 (+ tex +tex-flags+)))
         (tbits (nr8 (+ tex +tex-bits+)))
         (w (nr32 (+ tex +tex-width+)))
         (h (nr32 (+ tex +tex-height+)))
         (d (nr32 (+ tex +tex-depth+)))
         (sw (nvn-tex-swizzle-of (nr16 (+ tex +tex-swizzle+))))
         (stencil (if (logbitp 5 vs) (if (= (ash vs -6) 1) 1 0) (if (/= (logand tbits +nvn-tex-stencil+) 0) 1 0)))
         (chan (if (= depth-p 1) (nvn-tex-depth-channels fmt stencil) word))
         (layer 0)
         (address (nr64 (+ tex +tex-gpu+)))
         (o0 0) (o2 0) (o3 0) (o4 0) (o5 0) (o6 0) (o7 0))
    (declare (type (unsigned-byte 8) vs)
             (type (unsigned-byte 32) fmt target orig word int srgb depth-p tflags tbits w h d sw stencil chan layer
                   o0 o2 o3 o4 o5 o6 o7)
             (type (unsigned-byte 64) tf address))
    (if (= word 0)
        (progn
          (nvn-desc-write slot gpu-slot 0 0 0 0 0 0 0 0)
          0)
        (let ((s0 (ldb (byte 3 0) sw)) (s1 (ldb (byte 3 3) sw)) (s2 (ldb (byte 3 6) sw)) (s3 (ldb (byte 3 9) sw)))
          (declare (type (unsigned-byte 32) s0 s1 s2 s3))
          (when (logbitp 4 vs)
            (setq s0 (nr8 (+ v 10)) s1 (nr8 (+ v 11)) s2 (nr8 (+ v 12)) s3 (nr8 (+ v 13))))
          ;; a DEPTH24_STENCIL8 texture's stencil is R8G24 (#x0E) with an integer R, as API 55's driver writes it
          (setq o0 (logior (if (and (= stencil 1) (= fmt #x35)) #x24A0E (logand word #x7FFFF))
                           (ash (nvn-tex-swz chan s0 int) 19) (ash (nvn-tex-swz chan s1 int) 22)
                           (ash (nvn-tex-swz chan s2 int) 25) (ash (nvn-tex-swz chan s3 int) 28)))
          (setq o4 (ash srgb 22))
          (if (= target #xA)
              (progn                                       ; a buffer texture: header BUFFER, type 1D_BUFFER
                (setq o4 (logior o4 (ash 6 23) (logand (- w 1) #xFFFF)))
                (setq o3 (logand (ash (wrap 32 (- w 1)) -16) #xFFFF)))
              (progn
                ;; 1D arrays store layer count in height; normalize before block-height and layer-size math.
                (when (= orig 3) (setq d h))
                (when (or (= target 0) (= target 3)) (setq h 1))
                (let* ((bhp (ldb (byte 8 8) (nvn-tex-block-wh (nr32 (+ tex +tex-format+)))))
                       (uh (max 1 (floor (+ (max 1 h) bhp -1) bhp)))
                       (bh (if (= target +nvn-tex-target-3d+) 0 (nvn-tex-bh tbits uh)))
                       (bd (if (= target +nvn-tex-target-3d+) (nvn-tex-bd tflags d) 0)))
                  (declare (type (unsigned-byte 32) bhp uh bh bd))
                  (if (= (nvn-tex-linear-p tflags) 1)
                      (progn                               ; pitch: TWO_D_NO_MIPMAP, the sampler's border
                        (setq o2 (ash 2 21))
                        (setq o4 (logior o4 (ash 7 23) (ash 7 29)))
                        (setq o3 (logand (ash (nvn-tex-pitch fmt tflags (nr32 (+ tex +tex-stride+)) w) -5) #xFFFF)))
                      (let ((tt (case target (0 0) (1 1) (2 2) (3 4) (4 5) (5 1) (6 5) (7 1) (8 3) (9 8) (10 0) (otherwise 1))))
                        (declare (type (unsigned-byte 32) tt))
                        (when (and (= image 1) (or (= tt 3) (= tt 8))) (setq tt 5))
                        (setq o2 (logior (ash 3 21) (ash image 24)))
                        (setq o4 (logior o4 (ash tt 23) (ash 1 27) (ash 7 29)))
                        (setq o3 (logior (ash (logand bh 7) 3) (ash (logand bd 7) 6) (ash 1 16) (ash 1 17) (ash 1 18)))
                        (setq o6 (logior (ash 2 23) (ash 1 25)))))
                  (setq o5 (if (= target 7) 0 (ash 1 31)))
                  (setq o7 (ash (case (nr32 (+ tex +tex-samples+)) (2 5) (4 2) (8 4) (otherwise 0)) 8))
                  (when (logbitp 1 vs) (setq layer (nr16 (+ v 6))))
                  (setq address (+ address (* layer (nvn-tex-layer-size fmt tflags (nr32 (+ tex +tex-stride+)) tbits
                                                                         w h (max 1 (min 15 (nr32 (+ tex +tex-levels+))))))))
                (cond ((or (= target 3) (= target 4) (= target 6) (= target 9))
                       (let ((layers (if (and (logbitp 1 vs) (/= (nr16 (+ v 8)) 0)) (nr16 (+ v 8)) (wrap 32 (- d layer)))))
                         (declare (type (unsigned-byte 32) layers))
                         (setq d (if (and (= target 9) (= image 0)) (floor layers 6) layers))))
                      ((= target 8) (setq d (if (= image 1) 6 1)))
                      ((/= target 2) (setq d 1)))
                (setq o4 (logior o4 (logand (wrap 32 (- w 1)) #xFFFF)))
                (setq o5 (logior o5 (logand (wrap 32 (- h 1)) #xFFFF) (ash (logand (wrap 32 (- d 1)) #x3FFF) 16)))
                (let* ((levels (nr32 (+ tex +tex-levels+)))
                       (maxl (cond ((>= levels 16) 15) ((> levels 0) (- levels 1)) (t 0)))
                       (lo (if (logbitp 0 vs) (min maxl (nr8 (+ v 2))) 0))
                       (hi (if (and (logbitp 0 vs) (/= (nr8 (+ v 3)) 0)) (min maxl (+ lo (nr8 (+ v 3)) -1)) maxl)))
                  (declare (type (unsigned-byte 32) levels maxl lo hi))
                  (setq o3 (logior o3 (ash maxl 28)))
                  (setq o7 (logior o7 lo (ash hi 4)))))))
          (setq o2 (logior o2 (ldb (byte 16 32) address) (ash (logand (ash layer -3) #x1F) 16)
                           (ash (logand (ash layer -8) 7) 29)))
          (setq o4 (logior o4 (ash (logand layer 7) 16)))
          (nvn-desc-write slot gpu-slot o0 (ldb (byte 32 0) address) o2 o3 o4 o5 o6 o7)
          1))))

(defun nvn-desc-offset (dp id)
  "descriptor ID's byte offset in its pool's memory (ID already checked non-negative)"
  (declare (type (unsigned-byte 64) dp) (type (signed-byte 32) id))
  (+ (nr32 (+ dp +dpool-offset+)) (* (the (unsigned-byte 64) id) 32)))

(defun nvn-desc-addrs (dp id)
  "guest host-slot address and GPU address of descriptor ID of texture or sampler pool DP (both 0 when outside
   or the pool's memory has no storage, said once)"
  (declare (type (unsigned-byte 64) dp) (type (signed-byte 32) id))
  (let* ((pool (nr64 (+ dp +dpool-pool+)))
         (mem (if (= pool 0) 0 (nr64 (+ pool +mp-memory+))))
         (gpu (if (= pool 0) 0 (nr64 (+ pool +mp-gpu+))))
         (count (nr32 (+ dp +dpool-count+))))
    (declare (type (unsigned-byte 64) pool mem gpu) (type (unsigned-byte 32) count))
    (if (or (< id 0) (>= id count) (= mem 0) (>= count #x80000000))
        (progn
          (when (nvn-say-once 24)
            (say 0 "nvn: a descriptor " (dec id) " registered outside its pool of " (udec count)
                 " (the first; the others are not said)"))
          (values 0 0))
        (let ((off (nvn-desc-offset dp id)))
          (declare (type (unsigned-byte 64) off))
          (values (+ mem off) (if (= gpu 0) 0 (+ gpu off)))))))

(defun nvn-desc-slot (dp id)
  "the guest address of descriptor ID of a texture or sampler pool, 0 when it is outside the pool or the pool's
   memory has no storage (said once)"
  (declare (type (unsigned-byte 64) dp) (type (signed-byte 32) id))
  (multiple-value-bind (slot gpu-slot) (nvn-desc-addrs dp id)
    (declare (ignore gpu-slot))
    slot))

(defun nvn-texture-pool-register (tp id tex v image)
  "write TEX's header (through view V) at ID of texture pool TP: an empty one for no texture, or for a format with
   no header (said once)"
  (declare (type (unsigned-byte 64) tp tex v) (type (signed-byte 32) id) (type (unsigned-byte 32) image))
  (multiple-value-bind (slot gpu-slot) (nvn-desc-addrs tp id)
    (declare (type (unsigned-byte 64) slot gpu-slot))
    (cond ((= slot 0) nil)
          ((= tex 0) (nvn-desc-write slot gpu-slot 0 0 0 0 0 0 0 0))
          ((= (nvn-tic-write tex v image slot gpu-slot) 0)
           (when (nvn-say-once 25)
             (say 0 "nvn: a texture of format " (hex (nr32 (+ tex +tex-format+)) 2)
                  ", which has no texture header: an empty one (the first; the others are not said)")))))
  nil)

;;; ---- the hooks ---------------------------------------------------------------------------------------------

(defhook nvn-texture-builder-get-device "nvnTextureBuilderGetDevice"
  :family texture :ret :addr :args ((b :addr))
  (nr64 (+ b +texb-device+)))
(defhook nvn-texture-builder-get-flags "nvnTextureBuilderGetFlags"
  :family texture :ret :i32 :args ((b :addr)) :nvn-ret nvn-nvntextureflags :nvn-args (nvn-const-nvntexturebuilder*)
  (nr32 (+ b +texb-flags+)))
(defhook nvn-texture-builder-get-target "nvnTextureBuilderGetTarget"
  :family texture :ret :i32 :args ((b :addr)) :nvn-ret nvn-nvntexturetarget :nvn-args (nvn-const-nvntexturebuilder*)
  (nr32 (+ b +texb-target+)))
(defhook nvn-texture-builder-get-width "nvnTextureBuilderGetWidth"
  :family texture :ret :i32 :args ((b :addr)) :nvn-ret nvn-int :nvn-args (nvn-const-nvntexturebuilder*)
  (nr32 (+ b +texb-width+)))
(defhook nvn-texture-builder-get-height "nvnTextureBuilderGetHeight"
  :family texture :ret :i32 :args ((b :addr)) :nvn-ret nvn-int :nvn-args (nvn-const-nvntexturebuilder*)
  (nr32 (+ b +texb-height+)))
(defhook nvn-texture-builder-get-depth "nvnTextureBuilderGetDepth"
  :family texture :ret :i32 :args ((b :addr)) :nvn-ret nvn-int :nvn-args (nvn-const-nvntexturebuilder*)
  (nr32 (+ b +texb-depth+)))
(defhook nvn-texture-builder-get-levels "nvnTextureBuilderGetLevels"
  :family texture :ret :i32 :args ((b :addr)) :nvn-ret nvn-int :nvn-args (nvn-const-nvntexturebuilder*)
  (nr32 (+ b +texb-levels+)))
(defhook nvn-texture-builder-get-format "nvnTextureBuilderGetFormat"
  :family texture :ret :i32 :args ((b :addr)) :nvn-ret nvn-nvnformat :nvn-args (nvn-const-nvntexturebuilder*)
  (nr32 (+ b +texb-format+)))
(defhook nvn-texture-builder-get-samples "nvnTextureBuilderGetSamples"
  :family texture :ret :i32 :args ((b :addr)) :nvn-ret nvn-int :nvn-args (nvn-const-nvntexturebuilder*)
  (nr32 (+ b +texb-samples+)))
(defhook nvn-texture-builder-get-stride "nvnTextureBuilderGetStride"
  :family texture :ret :isize :args ((b :addr)) :nvn-ret nvn-ptrdiff_t :nvn-args (nvn-const-nvntexturebuilder*)
  (nr32 (+ b +texb-stride+)))
(defhook nvn-texture-builder-get-memory-pool "nvnTextureBuilderGetMemoryPool"
  :family texture :ret :addr :args ((b :addr)) :nvn-ret nvn-nvnmemorypool* :nvn-args (nvn-const-nvntexturebuilder*)
  (nr64 (+ b +texb-pool+)))
(defhook nvn-texture-builder-get-memory-offset "nvnTextureBuilderGetMemoryOffset"
  :family texture :ret :isize :args ((b :addr)) :nvn-ret nvn-ptrdiff_t :nvn-args (nvn-const-nvntexturebuilder*)
  (nr64 (+ b +texb-offset+)))
(defhook nvn-texture-builder-get-gltexture-name "nvnTextureBuilderGetGLTextureName"
  :family texture :ret :u32 :args ((b :addr)) :nvn-ret nvn-uint32_t :nvn-args (nvn-const-nvntexturebuilder*)
  (nr32 (+ b +texb-gl-name+)))
(defhook nvn-texture-builder-set-gltexture-name "nvnTextureBuilderSetGLTextureName"
  :family texture :ret :void :args ((b :addr) (name :u32)) :nvn-ret nvn-void :nvn-args (nvn-nvntexturebuilder* nvn-uint32_t)
  (nw32 (+ b +texb-gl-name+) (wrap 32 name)) 0)
(defhook nvn-texture-builder-get-packaged-texture-data "nvnTextureBuilderGetPackagedTextureData"
  :family texture :ret :addr :args ((b :addr)) :nvn-ret nvn-const-void* :nvn-args (nvn-const-nvntexturebuilder*)
  (nr64 (+ b +texb-packaged+)))
(defhook nvn-texture-builder-set-packaged-texture-data "nvnTextureBuilderSetPackagedTextureData"
  :family texture :ret :void :args ((b :addr) (data :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvntexturebuilder* nvn-const-void*)
  (nw64 (+ b +texb-packaged+) data) 0)
(defhook nvn-texture-builder-set-packaged-texture-layout "nvnTextureBuilderSetPackagedTextureLayout"
  :family texture :ret :void :args ((b :addr) (layout :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvntexturebuilder* nvn-const-nvnpackagedtexturelayout*)
  (nvn-texture-builder-set-packaged-texture-layout b layout))
(defhook nvn-texture-builder-get-packaged-texture-layout "nvnTextureBuilderGetPackagedTextureLayout"
  :family texture :ret :bool :args ((b :addr) (layout :addr))
  (nvn-texture-builder-get-packaged-texture-layout b layout))
(defhook nvn-texture-builder-set-size1-d "nvnTextureBuilderSetSize1D"
  :family texture :ret :void :args ((b :addr) (w :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvntexturebuilder* nvn-int)
  (nvn-texture-builder-set-size-1d b (wrap 32 w)))
(defhook nvn-texture-builder-set-swizzle "nvnTextureBuilderSetSwizzle"
  :family texture :ret :void :args ((b :addr) (r :i32) (g :i32) (bl :i32) (a :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvntexturebuilder* nvn-nvntextureswizzle nvn-nvntextureswizzle nvn-nvntextureswizzle nvn-nvntextureswizzle)
  (nvn-texture-builder-set-swizzle b (wrap 32 r) (wrap 32 g) (wrap 32 bl) (wrap 32 a)))
(defhook nvn-texture-builder-get-swizzle "nvnTextureBuilderGetSwizzle"
  :family texture :ret :void :args ((b :addr) (r :addr) (g :addr) (bl :addr) (a :addr)) :nvn-ret nvn-void :nvn-args (nvn-const-nvntexturebuilder* nvn-nvntextureswizzle* nvn-nvntextureswizzle* nvn-nvntextureswizzle* nvn-nvntextureswizzle*)
  (nvn-tex-put-swizzle (nr16 (+ b +texb-swizzle+)) r g bl a))
(defhook nvn-texture-builder-set-depth-stencil-mode "nvnTextureBuilderSetDepthStencilMode"
  :family texture :ret :void :args ((b :addr) (mode :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvntexturebuilder* nvn-nvntexturedepthstencilmode)
  (nvn-texture-builder-set-depth-stencil-mode b (wrap 32 mode)))
(defhook nvn-texture-builder-get-depth-stencil-mode "nvnTextureBuilderGetDepthStencilMode"
  :family texture :ret :i32 :args ((b :addr)) :nvn-ret nvn-nvntexturedepthstencilmode :nvn-args (nvn-const-nvntexturebuilder*)
  (ldb (byte 1 4) (nr8 (+ b +texb-bits+))))
(defhook nvn-texture-builder-get-storage-class "nvnTextureBuilderGetStorageClass"
  :family texture :ret :i32 :args ((b :addr)) :nvn-ret nvn-nvnstorageclass :nvn-args (nvn-const-nvntexturebuilder*)
  (nvn-texture-builder-storage-class b))
(defhook nvn-texture-builder-get-raw-storage-class "nvnTextureBuilderGetRawStorageClass"
  :family texture :ret :i32 :args ((b :addr))
  (nvn-tex-raw-storage-class (nr32 (+ b +texb-format+)) (nr32 (+ b +texb-flags+))))
(defhook nvn-texture-builder-get-zcull-storage-size "nvnTextureBuilderGetZCullStorageSize"
  :family texture :ret :usize :args ((b :addr)) :nvn-ret nvn-size_t :nvn-args (nvn-const-nvntexturebuilder*)
  (nvn-tex-zcull-size (nr32 (+ b +texb-format+)) (nr32 (+ b +texb-flags+)) (nr32 (+ b +texb-width+))
                      (nr32 (+ b +texb-height+)) (nr32 (+ b +texb-depth+))))
(defhook nvn-texture-builder-get-sparse-tile-layout "nvnTextureBuilderGetSparseTileLayout"
  :family texture :ret :void :args ((b :addr) (layout :addr)) :nvn-ret nvn-void :nvn-args (nvn-const-nvntexturebuilder* nvn-nvntexturesparsetilelayout*)
  (nvn-tex-sparse-tile-layout (nr32 (+ b +texb-format+)) (nr32 (+ b +texb-flags+)) (nr32 (+ b +texb-target+))
                              (nr32 (+ b +texb-width+)) (nr32 (+ b +texb-height+)) (nr32 (+ b +texb-depth+))
                              (nr32 (+ b +texb-levels+)) layout))
(defhook nvn-texture-builder-get-view-offset "nvnTextureBuilderGetViewOffset"
  :family texture :ret :isize :args ((b :addr) (v :addr))
  (nvn-texture-builder-get-view-offset b v))

(defhook nvn-texture-get-flags "nvnTextureGetFlags"
  :family texture :ret :i32 :args ((tex :addr)) :nvn-ret nvn-nvntextureflags :nvn-args (nvn-const-nvntexture*)
  (nr32 (+ tex +tex-flags+)))
(defhook nvn-texture-get-levels "nvnTextureGetLevels"
  :family texture :ret :i32 :args ((tex :addr)) :nvn-ret nvn-int :nvn-args (nvn-const-nvntexture*)
  (nr32 (+ tex +tex-levels+)))
(defhook nvn-texture-get-samples "nvnTextureGetSamples"
  :family texture :ret :i32 :args ((tex :addr)) :nvn-ret nvn-int :nvn-args (nvn-const-nvntexture*)
  (nr32 (+ tex +tex-samples+)))
(defhook nvn-texture-get-stride "nvnTextureGetStride"
  :family texture :ret :isize :args ((tex :addr)) :nvn-ret nvn-ptrdiff_t :nvn-args (nvn-const-nvntexture*)
  (nr32 (+ tex +tex-stride+)))
(defhook nvn-texture-get-memory-pool "nvnTextureGetMemoryPool"
  :family texture :ret :addr :args ((tex :addr)) :nvn-ret nvn-nvnmemorypool* :nvn-args (nvn-const-nvntexture*)
  (nr64 (+ tex +tex-pool+)))
(defhook nvn-texture-get-memory-offset "nvnTextureGetMemoryOffset"
  :family texture :ret :isize :args ((tex :addr)) :nvn-ret nvn-ptrdiff_t :nvn-args (nvn-const-nvntexture*)
  (nr64 (+ tex +tex-offset+)))
(defhook nvn-texture-get-swizzle "nvnTextureGetSwizzle"
  :family texture :ret :void :args ((tex :addr) (r :addr) (g :addr) (b :addr) (a :addr)) :nvn-ret nvn-void :nvn-args (nvn-const-nvntexture* nvn-nvntextureswizzle* nvn-nvntextureswizzle* nvn-nvntextureswizzle* nvn-nvntextureswizzle*)
  (nvn-tex-put-swizzle (nr16 (+ tex +tex-swizzle+)) r g b a))
(defhook nvn-texture-get-depth-stencil-mode "nvnTextureGetDepthStencilMode"
  :family texture :ret :i32 :args ((tex :addr)) :nvn-ret nvn-nvntexturedepthstencilmode :nvn-args (nvn-const-nvntexture*)
  (ldb (byte 1 4) (nr8 (+ tex +tex-bits+))))
(defhook nvn-texture-get-storage-class "nvnTextureGetStorageClass"
  :family texture :ret :i32 :args ((tex :addr)) :nvn-ret nvn-nvnstorageclass :nvn-args (nvn-const-nvntexture*)
  (nvn-texture-storage-class tex))
(defhook nvn-texture-get-raw-storage-class "nvnTextureGetRawStorageClass"
  :family texture :ret :i32 :args ((tex :addr))
  (nvn-tex-raw-storage-class (nr32 (+ tex +tex-format+)) (nr32 (+ tex +tex-flags+))))
(defhook nvn-texture-get-zcull-storage-size "nvnTextureGetZCullStorageSize"
  :family texture :ret :usize :args ((tex :addr)) :nvn-ret nvn-size_t :nvn-args (nvn-const-nvntexture*)
  (nvn-tex-zcull-size (nr32 (+ tex +tex-format+)) (nr32 (+ tex +tex-flags+)) (nr32 (+ tex +tex-width+))
                      (nr32 (+ tex +tex-height+)) (nr32 (+ tex +tex-depth+))))
(defhook nvn-texture-get-sparse-tile-layout "nvnTextureGetSparseTileLayout"
  :family texture :ret :void :args ((tex :addr) (layout :addr)) :nvn-ret nvn-void :nvn-args (nvn-const-nvntexture* nvn-nvntexturesparsetilelayout*)
  (nvn-tex-sparse-tile-layout (nr32 (+ tex +tex-format+)) (nr32 (+ tex +tex-flags+)) (nr32 (+ tex +tex-target+))
                              (nr32 (+ tex +tex-width+)) (nr32 (+ tex +tex-height+)) (nr32 (+ tex +tex-depth+))
                              (nr32 (+ tex +tex-levels+)) layout))
(defhook nvn-texture-get-view-offset "nvnTextureGetViewOffset"
  :family texture :ret :isize :args ((tex :addr) (v :addr)) :nvn-ret nvn-ptrdiff_t :nvn-args (nvn-const-nvntexture* nvn-const-nvntextureview*)
  (nvn-texture-get-view-offset tex v))
(defhook nvn-texture-compare "nvnTextureCompare"
  :family texture :ret :bool :args ((a :addr) (b :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-const-nvntexture* nvn-const-nvntexture*)
  (nvn-texture-compare a b))
(defhook nvn-texture-flush-texels "nvnTextureFlushTexels"
  :family texture :ret :void :args ((tex :addr) (v :addr) (region :addr)) :nvn-ret nvn-void :nvn-args (nvn-const-nvntexture* nvn-const-nvntextureview* nvn-const-nvncopyregion*)
  (let ((gpu (nr64 (+ tex +tex-gpu+))) (sz (nr64 (+ tex +tex-size+))))
    (when (and (/= tex 0) (/= gpu 0) (> sz 0))
      (nv-gpu-wait-idle)
      (mx-wrote gpu sz)))
  0)
(defhook nvn-texture-invalidate-texels "nvnTextureInvalidateTexels"
  :family texture :ret :void :args ((tex :addr) (v :addr) (region :addr)) :nvn-ret nvn-void :nvn-args (nvn-const-nvntexture* nvn-const-nvntextureview* nvn-const-nvncopyregion*)
  (let ((gpu (nr64 (+ tex +tex-gpu+))) (sz (nr64 (+ tex +tex-size+))))
    (when (and (/= tex 0) (/= gpu 0) (> sz 0))
      (nv-gpu-wait-idle)
      (mx-before-read gpu sz)))
  0)
(defhook nvn-texture-read-texels "nvnTextureReadTexels"
  :family texture :ret :void :args ((tex :addr) (v :addr) (region :addr) (dst :addr)) :nvn-ret nvn-void :nvn-args (nvn-const-nvntexture* nvn-const-nvntextureview* nvn-const-nvncopyregion* nvn-void*)
  (nvn-texture-texels tex v region dst 0 0 0))
(defhook nvn-texture-write-texels "nvnTextureWriteTexels"
  :family texture :ret :void :args ((tex :addr) (v :addr) (region :addr) (src :addr)) :nvn-ret nvn-void :nvn-args (nvn-const-nvntexture* nvn-const-nvntextureview* nvn-const-nvncopyregion* nvn-const-void*)
  (nvn-texture-texels tex v region src 0 0 1))
(defhook nvn-texture-read-texels-strided "nvnTextureReadTexelsStrided"
  :family texture :ret :void :args ((tex :addr) (v :addr) (region :addr) (dst :addr) (row :isize) (image :isize)) :nvn-ret nvn-void :nvn-args (nvn-const-nvntexture* nvn-const-nvntextureview* nvn-const-nvncopyregion* nvn-void* nvn-ptrdiff_t nvn-ptrdiff_t)
  (nvn-texture-texels tex v region dst row image 0))
(defhook nvn-texture-write-texels-strided "nvnTextureWriteTexelsStrided"
  :family texture :ret :void :args ((tex :addr) (v :addr) (region :addr) (src :addr) (row :isize) (image :isize)) :nvn-ret nvn-void :nvn-args (nvn-const-nvntexture* nvn-const-nvntextureview* nvn-const-nvncopyregion* nvn-const-void* nvn-ptrdiff_t nvn-ptrdiff_t)
  (nvn-texture-texels tex v region src row image 1))
(defhook nvn-texture-get-nv-rm-surface-nvx "nvnTextureGetNvRmSurfaceNVX"
  :family texture :ret :void :args ((tex :addr) (unused :addr) (surface :addr))
  (nvn-texture-get-nv-rm-surface-nvx tex surface))

(defhook nvn-texture-view-set-defaults "nvnTextureViewSetDefaults"
  :family texture :ret :void :args ((v :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvntextureview*)
  (nvn-zero v 16) 0)
(defhook nvn-texture-view-set-levels "nvnTextureViewSetLevels"
  :family texture :ret :void :args ((v :addr) (base :i32) (n :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvntextureview* nvn-int nvn-int)
  (nvn-texture-view-set v 1) (nw8 (+ v 2) (wrap 8 base)) (nw8 (+ v 3) (wrap 8 n)) 0)
(defhook nvn-texture-view-set-layers "nvnTextureViewSetLayers"
  :family texture :ret :void :args ((v :addr) (lo :i32) (n :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvntextureview* nvn-int nvn-int)
  (nvn-texture-view-set v 2) (nw16 (+ v 6) (wrap 16 lo)) (nw16 (+ v 8) (wrap 16 n)) 0)
(defhook nvn-texture-view-set-format "nvnTextureViewSetFormat"
  :family texture :ret :void :args ((v :addr) (format :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvntextureview* nvn-nvnformat)
  (nvn-texture-view-set v 4) (nw16 (+ v 4) (wrap 16 format)) 0)
(defhook nvn-texture-view-set-target "nvnTextureViewSetTarget"
  :family texture :ret :void :args ((v :addr) (target :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvntextureview* nvn-nvntexturetarget)
  (nvn-texture-view-set v 8) (nw8 (+ v 1) (wrap 8 target)) 0)
(defhook nvn-texture-view-set-swizzle "nvnTextureViewSetSwizzle"
  :family texture :ret :void :args ((v :addr) (r :i32) (g :i32) (b :i32) (a :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvntextureview* nvn-nvntextureswizzle nvn-nvntextureswizzle nvn-nvntextureswizzle nvn-nvntextureswizzle)
  (nvn-texture-view-set v #x10)
  (nw8 (+ v 10) (wrap 8 r)) (nw8 (+ v 11) (wrap 8 g)) (nw8 (+ v 12) (wrap 8 b)) (nw8 (+ v 13) (wrap 8 a))
  0)
(defhook nvn-texture-view-set-depth-stencil-mode "nvnTextureViewSetDepthStencilMode"
  :family texture :ret :void :args ((v :addr) (mode :i32)) :nvn-ret nvn-void :nvn-args (nvn-nvntextureview* nvn-nvntexturedepthstencilmode)
  (nw8 v (logior (logand (nr8 v) #x3F) #x20 (ash (logand mode 3) 6))) 0)
(defhook nvn-texture-view-get-levels "nvnTextureViewGetLevels"
  :family texture :ret :bool :args ((v :addr) (base :addr) (n :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-const-nvntextureview* nvn-int* nvn-int*)
  (nw32 base (nr8 (+ v 2))) (nw32 n (nr8 (+ v 3))) (ldb (byte 1 0) (nr8 v)))
(defhook nvn-texture-view-get-layers "nvnTextureViewGetLayers"
  :family texture :ret :bool :args ((v :addr) (lo :addr) (n :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-const-nvntextureview* nvn-int* nvn-int*)
  (nw32 lo (nr16 (+ v 6))) (nw32 n (nr16 (+ v 8))) (ldb (byte 1 1) (nr8 v)))
(defhook nvn-texture-view-get-format "nvnTextureViewGetFormat"
  :family texture :ret :bool :args ((v :addr) (format :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-const-nvntextureview* nvn-nvnformat*)
  (nw32 format (nr16 (+ v 4))) (ldb (byte 1 2) (nr8 v)))
(defhook nvn-texture-view-get-target "nvnTextureViewGetTarget"
  :family texture :ret :bool :args ((v :addr) (target :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-const-nvntextureview* nvn-nvntexturetarget*)
  (nw32 target (nr8 (+ v 1))) (ldb (byte 1 3) (nr8 v)))
(defhook nvn-texture-view-get-swizzle "nvnTextureViewGetSwizzle"
  :family texture :ret :bool :args ((v :addr) (r :addr) (g :addr) (b :addr) (a :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-const-nvntextureview* nvn-nvntextureswizzle* nvn-nvntextureswizzle* nvn-nvntextureswizzle* nvn-nvntextureswizzle*)
  (nvn-texture-view-get-swizzle v r g b a))
(defhook nvn-texture-view-get-depth-stencil-mode "nvnTextureViewGetDepthStencilMode"
  :family texture :ret :bool :args ((v :addr) (mode :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-const-nvntextureview* nvn-nvntexturedepthstencilmode*)
  (nw32 mode (ash (nr8 v) -6)) (ldb (byte 1 5) (nr8 v)))
(defhook nvn-texture-view-compare "nvnTextureViewCompare"
  :family texture :ret :bool :args ((a :addr) (b :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-const-nvntextureview* nvn-const-nvntextureview*)
  (nvn-texture-view-compare a b))

(defhook nvn-texture-pool-get-memory-pool "nvnTexturePoolGetMemoryPool"
  :family texture :ret :addr :args ((tp :addr)) :nvn-ret nvn-const-nvnmemorypool* :nvn-args (nvn-const-nvntexturepool*)
  (nr64 (+ tp +dpool-pool+)))
(defhook nvn-texture-pool-get-memory-offset "nvnTexturePoolGetMemoryOffset"
  :family texture :ret :isize :args ((tp :addr)) :nvn-ret nvn-ptrdiff_t :nvn-args (nvn-const-nvntexturepool*)
  (nr32 (+ tp +dpool-offset+)))
(defhook nvn-texture-pool-get-size "nvnTexturePoolGetSize"
  :family texture :ret :i32 :args ((tp :addr)) :nvn-ret nvn-int :nvn-args (nvn-const-nvntexturepool*)
  (nr32 (+ tp +dpool-count+)))
(defhook nvn-texture-pool-register-texture "nvnTexturePoolRegisterTexture"
  :family texture :ret :void :args ((tp :addr) (id :i32) (tex :addr) (v :addr)) :nvn-ret nvn-void :nvn-args (nvn-const-nvntexturepool* nvn-int nvn-const-nvntexture* nvn-const-nvntextureview*)
  (nvn-texture-pool-register tp id tex v 0))
(defhook nvn-texture-pool-register-image "nvnTexturePoolRegisterImage"
  :family texture :ret :void :args ((tp :addr) (id :i32) (tex :addr) (v :addr)) :nvn-ret nvn-void :nvn-args (nvn-const-nvntexturepool* nvn-int nvn-const-nvntexture* nvn-const-nvntextureview*)
  (nvn-texture-pool-register tp id tex v 1))

(lock-allow machine :gpu-wait nvn-texture-texels :issue 5169)
(lock-allow machine :gpu-wait os.horizon.nn::hk/nvn-texture-invalidate-texels :issue 5169)
