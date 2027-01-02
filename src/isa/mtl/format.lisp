;;;; format.lisp - Metal pixel formats as core texel formats, and guest formats lowered to them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Maps canonical src/core/texfmt.lisp formats to MTLPixelFormat (and
;;;; MTLVertexFormat for vertex attributes) using the build's
;;;; <build>/gen/mtlformats.lisp capabilities (*MTL-FORMAT-SUPPORT*).
;;;;
;;;; Metal packed 16-bit and 32-bit pixel formats name components LSB-to-MSB
;;;; in [MTLSDK] (MTLPixelFormat.h), whereas core texfmt words list fields
;;;; MSB-to-LSB:
;;;;   MTLPixelFormatB5G6R5Unorm  -> (16 (r 5 unorm) (g 6 unorm) (b 5 unorm))
;;;;   MTLPixelFormatA1BGR5Unorm  -> (16 (r 5 unorm) (g 5 unorm) (b 5 unorm) (a 1 unorm))
;;;;   MTLPixelFormatBGR5A1Unorm  -> (16 (a 1 unorm) (r 5 unorm) (g 5 unorm) (b 5 unorm))
;;;;   MTLPixelFormatABGR4Unorm   -> (16 (r 4 unorm) (g 4 unorm) (b 4 unorm) (a 4 unorm))
;;;;   MTLPixelFormatRGB10A2Unorm -> (32 (a 2 unorm) (b 10 unorm) (g 10 unorm) (r 10 unorm))
;;;;   MTLPixelFormatBGR10A2Unorm -> (32 (a 2 unorm) (r 10 unorm) (g 10 unorm) (b 10 unorm))
;;;;   MTLPixelFormatRG11B10Float -> (32 (b 10 ufloat) (g 11 ufloat) (r 11 ufloat))
;;;;
;;;; Depth24Unorm_Stencil8 is unsupported on Apple GPUs ([MTLFST] pp. 11-15),
;;;; so D24S8 guest depth/stencil formats fall back to Depth32Float_Stencil8.
;;;; Native ASTC (4x4, 6x6, 8x8) and BC1-BC7 (Apple9+ or forced) are
;;;; registered directly.

(in-package :isa.mtl)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *mtl-spec-format-support*
    (let ((rt '(:filter :write :color :blend :msaa :sparse))
          (pk '(:filter :color :blend :msaa :resolve :sparse))
          (ft '(:write :color :blend :msaa :sparse)))
      (append
       (mapcar (lambda (n) (cons n rt))
               '("MTLPixelFormatA8Unorm" "MTLPixelFormatR8Unorm" "MTLPixelFormatR8Unorm_sRGB"
                 "MTLPixelFormatR8Snorm" "MTLPixelFormatR16Unorm" "MTLPixelFormatR16Snorm"
                 "MTLPixelFormatR16Float" "MTLPixelFormatRG8Unorm" "MTLPixelFormatRG8Unorm_sRGB"
                 "MTLPixelFormatRG8Snorm" "MTLPixelFormatRG16Unorm" "MTLPixelFormatRG16Snorm"
                 "MTLPixelFormatRG16Float" "MTLPixelFormatRGBA8Unorm" "MTLPixelFormatRGBA8Unorm_sRGB"
                 "MTLPixelFormatRGBA8Snorm" "MTLPixelFormatBGRA8Unorm" "MTLPixelFormatBGRA8Unorm_sRGB"
                 "MTLPixelFormatRGB10A2Unorm" "MTLPixelFormatBGR10A2Unorm" "MTLPixelFormatRG11B10Float"
                 "MTLPixelFormatRGBA16Unorm" "MTLPixelFormatRGBA16Snorm" "MTLPixelFormatRGBA16Float"))
       (mapcar (lambda (n) (cons n pk))
               '("MTLPixelFormatB5G6R5Unorm" "MTLPixelFormatA1BGR5Unorm"
                 "MTLPixelFormatABGR4Unorm" "MTLPixelFormatBGR5A1Unorm"))
       (mapcar (lambda (n) (cons n ft))
               '("MTLPixelFormatR32Float" "MTLPixelFormatRG32Float" "MTLPixelFormatRGBA32Float"))
       '(("MTLPixelFormatDepth16Unorm" :filter :msaa :resolve)
         ("MTLPixelFormatDepth32Float" :msaa :resolve)
         ("MTLPixelFormatStencil8" :msaa :resolve)
         ("MTLPixelFormatDepth32Float_Stencil8" :msaa :resolve)
         ("MTLPixelFormatASTC_4x4_LDR" :filter :sparse)
         ("MTLPixelFormatASTC_4x4_sRGB" :filter :sparse)
         ("MTLPixelFormatASTC_6x6_LDR" :filter :sparse)
         ("MTLPixelFormatASTC_6x6_sRGB" :filter :sparse)
         ("MTLPixelFormatASTC_8x8_LDR" :filter :sparse)
         ("MTLPixelFormatASTC_8x8_sRGB" :filter :sparse))))
    "baseline Apple7 Metal 4 pixel format capabilities when *mtl-format-support* is absent")

  (unless *mtl-format-support*
    (setq *mtl-format-support* (make-hash-table :test 'equal))
    (dolist (f *mtl-spec-format-support*)
      (setf (gethash (car f) *mtl-format-support*) (cdr f)))
    (setf (gethash :source *mtl-format-support*) :spec
          (gethash :family *mtl-format-support*) "apple7"))

  (defun mtl-sym (name)
    (intern (string-upcase name) :isa.mtl))

  ;; Ordinary and packed Metal pixel formats -> (words channels stencil-p)
  (defparameter *mtl-pixel-format-defs*
    '(("MTLPixelFormatA8Unorm" ((8 (a 8 unorm))) (0 0 0 a) nil)
      ("MTLPixelFormatR8Unorm" ((8 (r 8 unorm))) nil nil)
      ("MTLPixelFormatR8Unorm_sRGB" ((8 (r 8 srgb))) nil nil)
      ("MTLPixelFormatR8Snorm" ((8 (r 8 snorm))) nil nil)
      ("MTLPixelFormatR8Uint" ((8 (r 8 uint))) nil nil)
      ("MTLPixelFormatR8Sint" ((8 (r 8 sint))) nil nil)
      ("MTLPixelFormatR16Unorm" ((16 (r 16 unorm))) nil nil)
      ("MTLPixelFormatR16Snorm" ((16 (r 16 snorm))) nil nil)
      ("MTLPixelFormatR16Uint" ((16 (r 16 uint))) nil nil)
      ("MTLPixelFormatR16Sint" ((16 (r 16 sint))) nil nil)
      ("MTLPixelFormatR16Float" ((16 (r 16 sfloat))) nil nil)
      ("MTLPixelFormatRG8Unorm" ((8 (r 8 unorm)) (8 (g 8 unorm))) nil nil)
      ("MTLPixelFormatRG8Unorm_sRGB" ((8 (r 8 srgb)) (8 (g 8 srgb))) nil nil)
      ("MTLPixelFormatRG8Snorm" ((8 (r 8 snorm)) (8 (g 8 snorm))) nil nil)
      ("MTLPixelFormatRG8Uint" ((8 (r 8 uint)) (8 (g 8 uint))) nil nil)
      ("MTLPixelFormatRG8Sint" ((8 (r 8 sint)) (8 (g 8 sint))) nil nil)
      ;; Packed 16-bit (Metal names LSB-to-MSB; texfmt words are MSB-to-LSB)
      ("MTLPixelFormatB5G6R5Unorm" ((16 (r 5 unorm) (g 6 unorm) (b 5 unorm))) nil nil)
      ("MTLPixelFormatA1BGR5Unorm" ((16 (r 5 unorm) (g 5 unorm) (b 5 unorm) (a 1 unorm))) nil nil)
      ("MTLPixelFormatABGR4Unorm" ((16 (r 4 unorm) (g 4 unorm) (b 4 unorm) (a 4 unorm))) nil nil)
      ("MTLPixelFormatBGR5A1Unorm" ((16 (a 1 unorm) (r 5 unorm) (g 5 unorm) (b 5 unorm))) nil nil)
      ;; Ordinary 32-bit
      ("MTLPixelFormatR32Uint" ((32 (r 32 uint))) nil nil)
      ("MTLPixelFormatR32Sint" ((32 (r 32 sint))) nil nil)
      ("MTLPixelFormatR32Float" ((32 (r 32 sfloat))) nil nil)
      ("MTLPixelFormatRG16Unorm" ((16 (r 16 unorm)) (16 (g 16 unorm))) nil nil)
      ("MTLPixelFormatRG16Snorm" ((16 (r 16 snorm)) (16 (g 16 snorm))) nil nil)
      ("MTLPixelFormatRG16Uint" ((16 (r 16 uint)) (16 (g 16 uint))) nil nil)
      ("MTLPixelFormatRG16Sint" ((16 (r 16 sint)) (16 (g 16 sint))) nil nil)
      ("MTLPixelFormatRG16Float" ((16 (r 16 sfloat)) (16 (g 16 sfloat))) nil nil)
      ("MTLPixelFormatRGBA8Unorm" ((8 (r 8 unorm)) (8 (g 8 unorm)) (8 (b 8 unorm)) (8 (a 8 unorm))) nil nil)
      ("MTLPixelFormatRGBA8Unorm_sRGB" ((8 (r 8 srgb)) (8 (g 8 srgb)) (8 (b 8 srgb)) (8 (a 8 unorm))) nil nil)
      ("MTLPixelFormatRGBA8Snorm" ((8 (r 8 snorm)) (8 (g 8 snorm)) (8 (b 8 snorm)) (8 (a 8 snorm))) nil nil)
      ("MTLPixelFormatRGBA8Uint" ((8 (r 8 uint)) (8 (g 8 uint)) (8 (b 8 uint)) (8 (a 8 uint))) nil nil)
      ("MTLPixelFormatRGBA8Sint" ((8 (r 8 sint)) (8 (g 8 sint)) (8 (b 8 sint)) (8 (a 8 sint))) nil nil)
      ("MTLPixelFormatBGRA8Unorm" ((8 (b 8 unorm)) (8 (g 8 unorm)) (8 (r 8 unorm)) (8 (a 8 unorm))) nil nil)
      ("MTLPixelFormatBGRA8Unorm_sRGB" ((8 (b 8 srgb)) (8 (g 8 srgb)) (8 (r 8 srgb)) (8 (a 8 unorm))) nil nil)
      ;; Packed 32-bit (LSB-to-MSB in Metal -> MSB-to-LSB here)
      ("MTLPixelFormatRGB10A2Unorm" ((32 (a 2 unorm) (b 10 unorm) (g 10 unorm) (r 10 unorm))) nil nil)
      ("MTLPixelFormatBGR10A2Unorm" ((32 (a 2 unorm) (r 10 unorm) (g 10 unorm) (b 10 unorm))) nil nil)
      ("MTLPixelFormatRGB10A2Uint" ((32 (a 2 uint) (b 10 uint) (g 10 uint) (r 10 uint))) nil nil)
      ("MTLPixelFormatRG11B10Float" ((32 (b 10 ufloat) (g 11 ufloat) (r 11 ufloat))) nil nil)
      ;; Ordinary 64-bit
      ("MTLPixelFormatRG32Uint" ((32 (r 32 uint)) (32 (g 32 uint))) nil nil)
      ("MTLPixelFormatRG32Sint" ((32 (r 32 sint)) (32 (g 32 sint))) nil nil)
      ("MTLPixelFormatRG32Float" ((32 (r 32 sfloat)) (32 (g 32 sfloat))) nil nil)
      ("MTLPixelFormatRGBA16Unorm" ((16 (r 16 unorm)) (16 (g 16 unorm)) (16 (b 16 unorm)) (16 (a 16 unorm))) nil nil)
      ("MTLPixelFormatRGBA16Snorm" ((16 (r 16 snorm)) (16 (g 16 snorm)) (16 (b 16 snorm)) (16 (a 16 snorm))) nil nil)
      ("MTLPixelFormatRGBA16Uint" ((16 (r 16 uint)) (16 (g 16 uint)) (16 (b 16 uint)) (16 (a 16 uint))) nil nil)
      ("MTLPixelFormatRGBA16Sint" ((16 (r 16 sint)) (16 (g 16 sint)) (16 (b 16 sint)) (16 (a 16 sint))) nil nil)
      ("MTLPixelFormatRGBA16Float" ((16 (r 16 sfloat)) (16 (g 16 sfloat)) (16 (b 16 sfloat)) (16 (a 16 sfloat))) nil nil)
      ;; Ordinary 128-bit
      ("MTLPixelFormatRGBA32Uint" ((32 (r 32 uint)) (32 (g 32 uint)) (32 (b 32 uint)) (32 (a 32 uint))) nil nil)
      ("MTLPixelFormatRGBA32Sint" ((32 (r 32 sint)) (32 (g 32 sint)) (32 (b 32 sint)) (32 (a 32 sint))) nil nil)
      ("MTLPixelFormatRGBA32Float" ((32 (r 32 sfloat)) (32 (g 32 sfloat)) (32 (b 32 sfloat)) (32 (a 32 sfloat))) nil nil)
      ;; Depth / stencil (Depth24Unorm_Stencil8 has empty caps on Apple Silicon)
      ("MTLPixelFormatDepth16Unorm" ((16 (d 16 unorm))) (d 0 0 1) nil)
      ("MTLPixelFormatDepth32Float" ((32 (d 32 sfloat))) (d 0 0 1) nil)
      ("MTLPixelFormatDepth24Unorm_Stencil8" ((32 (x 8 unorm) (d 24 unorm))) (d 0 0 1) t)
      ("MTLPixelFormatDepth32Float_Stencil8" ((32 (d 32 sfloat))) (d 0 0 1) t)))

  ;; Compressed Metal formats -> (codec block channels)
  (defparameter *mtl-compressed-format-defs*
    '(("MTLPixelFormatBC1_RGBA" "BC1_RGBA" (4 4 8) (r g b a))
      ("MTLPixelFormatBC1_RGBA_sRGB" "BC1_RGBA" (4 4 8) (r g b a))
      ("MTLPixelFormatBC2_RGBA" "BC2" (4 4 16) (r g b a))
      ("MTLPixelFormatBC2_RGBA_sRGB" "BC2" (4 4 16) (r g b a))
      ("MTLPixelFormatBC3_RGBA" "BC3" (4 4 16) (r g b a))
      ("MTLPixelFormatBC3_RGBA_sRGB" "BC3" (4 4 16) (r g b a))
      ("MTLPixelFormatBC4_RUnorm" "BC4" (4 4 8) (r 0 0 1))
      ("MTLPixelFormatBC4_RSnorm" "BC4_SNORM" (4 4 8) (r 0 0 1))
      ("MTLPixelFormatBC5_RGUnorm" "BC5" (4 4 16) (r g 0 1))
      ("MTLPixelFormatBC5_RGSnorm" "BC5_SNORM" (4 4 16) (r g 0 1))
      ("MTLPixelFormatBC6H_RGBFloat" "BC6H_SF16" (4 4 16) (r g b 1))
      ("MTLPixelFormatBC6H_RGBUfloat" "BC6H_UF16" (4 4 16) (r g b 1))
      ("MTLPixelFormatBC7_RGBAUnorm" "BC7" (4 4 16) (r g b a))
      ("MTLPixelFormatBC7_RGBAUnorm_sRGB" "BC7" (4 4 16) (r g b a))
      ("MTLPixelFormatASTC_4x4_LDR" "ASTC_4x4" (4 4 16) (r g b a))
      ("MTLPixelFormatASTC_4x4_sRGB" "ASTC_4x4" (4 4 16) (r g b a))
      ("MTLPixelFormatASTC_4x4_HDR" "ASTC_4x4_HDR" (4 4 16) (r g b a))
      ("MTLPixelFormatASTC_6x6_LDR" "ASTC_6x6" (6 6 16) (r g b a))
      ("MTLPixelFormatASTC_6x6_sRGB" "ASTC_6x6" (6 6 16) (r g b a))
      ("MTLPixelFormatASTC_8x8_LDR" "ASTC_8x8" (8 8 16) (r g b a))
      ("MTLPixelFormatASTC_8x8_sRGB" "ASTC_8x8" (8 8 16) (r g b a))))

  ;; Vertex formats: MTLPixelFormat -> (MTLVertexFormat words)
  (defparameter *mtl-vertex-format-map*
    '(("MTLPixelFormatR8Unorm" "MTLVertexFormatUCharNormalized" ((8 (r 8 unorm))))
      ("MTLPixelFormatRG8Unorm" "MTLVertexFormatUChar2Normalized" ((8 (r 8 unorm)) (8 (g 8 unorm))))
      ("MTLPixelFormatRGB8Unorm" "MTLVertexFormatUChar3Normalized" ((8 (r 8 unorm)) (8 (g 8 unorm)) (8 (b 8 unorm))))
      ("MTLPixelFormatRGBA8Unorm" "MTLVertexFormatUChar4Normalized" ((8 (r 8 unorm)) (8 (g 8 unorm)) (8 (b 8 unorm)) (8 (a 8 unorm))))
      ("MTLPixelFormatBGRA8Unorm" "MTLVertexFormatUChar4Normalized_BGRA" nil)
      ("MTLPixelFormatR8Snorm" "MTLVertexFormatCharNormalized" ((8 (r 8 snorm))))
      ("MTLPixelFormatRG8Snorm" "MTLVertexFormatChar2Normalized" ((8 (r 8 snorm)) (8 (g 8 snorm))))
      ("MTLPixelFormatRGB8Snorm" "MTLVertexFormatChar3Normalized" ((8 (r 8 snorm)) (8 (g 8 snorm)) (8 (b 8 snorm))))
      ("MTLPixelFormatRGBA8Snorm" "MTLVertexFormatChar4Normalized" ((8 (r 8 snorm)) (8 (g 8 snorm)) (8 (b 8 snorm)) (8 (a 8 snorm))))
      ("MTLPixelFormatR8Uint" "MTLVertexFormatUChar" nil)
      ("MTLPixelFormatRG8Uint" "MTLVertexFormatUChar2" nil)
      ("MTLPixelFormatRGBA8Uint" "MTLVertexFormatUChar4" nil)
      ("MTLPixelFormatR8Sint" "MTLVertexFormatChar" nil)
      ("MTLPixelFormatRG8Sint" "MTLVertexFormatChar2" nil)
      ("MTLPixelFormatRGBA8Sint" "MTLVertexFormatChar4" nil)
      ("MTLPixelFormatR16Unorm" "MTLVertexFormatUShortNormalized" nil)
      ("MTLPixelFormatRG16Unorm" "MTLVertexFormatUShort2Normalized" nil)
      ("MTLPixelFormatRGB16Unorm" "MTLVertexFormatUShort3Normalized" ((16 (r 16 unorm)) (16 (g 16 unorm)) (16 (b 16 unorm))))
      ("MTLPixelFormatRGBA16Unorm" "MTLVertexFormatUShort4Normalized" nil)
      ("MTLPixelFormatR16Snorm" "MTLVertexFormatShortNormalized" nil)
      ("MTLPixelFormatRG16Snorm" "MTLVertexFormatShort2Normalized" nil)
      ("MTLPixelFormatRGB16Snorm" "MTLVertexFormatShort3Normalized" ((16 (r 16 snorm)) (16 (g 16 snorm)) (16 (b 16 snorm))))
      ("MTLPixelFormatRGBA16Snorm" "MTLVertexFormatShort4Normalized" nil)
      ("MTLPixelFormatR16Uint" "MTLVertexFormatUShort" nil)
      ("MTLPixelFormatRG16Uint" "MTLVertexFormatUShort2" nil)
      ("MTLPixelFormatRGBA16Uint" "MTLVertexFormatUShort4" nil)
      ("MTLPixelFormatR16Sint" "MTLVertexFormatShort" nil)
      ("MTLPixelFormatRG16Sint" "MTLVertexFormatShort2" nil)
      ("MTLPixelFormatRGBA16Sint" "MTLVertexFormatShort4" nil)
      ("MTLPixelFormatR16Float" "MTLVertexFormatHalf" nil)
      ("MTLPixelFormatRG16Float" "MTLVertexFormatHalf2" nil)
      ("MTLPixelFormatRGB16Float" "MTLVertexFormatHalf3" ((16 (r 16 sfloat)) (16 (g 16 sfloat)) (16 (b 16 sfloat))))
      ("MTLPixelFormatRGBA16Float" "MTLVertexFormatHalf4" nil)
      ("MTLPixelFormatR32Float" "MTLVertexFormatFloat" nil)
      ("MTLPixelFormatRG32Float" "MTLVertexFormatFloat2" nil)
      ("MTLPixelFormatRGB32Float" "MTLVertexFormatFloat3" ((32 (r 32 sfloat)) (32 (g 32 sfloat)) (32 (b 32 sfloat))))
      ("MTLPixelFormatRGBA32Float" "MTLVertexFormatFloat4" nil)
      ("MTLPixelFormatR32Int" "MTLVertexFormatInt" nil)
      ("MTLPixelFormatR32Sint" "MTLVertexFormatInt" nil)
      ("MTLPixelFormatRG32Sint" "MTLVertexFormatInt2" nil)
      ("MTLPixelFormatRGB32Sint" "MTLVertexFormatInt3" ((32 (r 32 sint)) (32 (g 32 sint)) (32 (b 32 sint))))
      ("MTLPixelFormatRGBA32Sint" "MTLVertexFormatInt4" nil)
      ("MTLPixelFormatR32Uint" "MTLVertexFormatUInt" nil)
      ("MTLPixelFormatRG32Uint" "MTLVertexFormatUInt2" nil)
      ("MTLPixelFormatRGB32Uint" "MTLVertexFormatUInt3" ((32 (r 32 uint)) (32 (g 32 uint)) (32 (b 32 uint))))
      ("MTLPixelFormatRGBA32Uint" "MTLVertexFormatUInt4" nil)
      ("MTLPixelFormatRGB10A2Unorm" "MTLVertexFormatUInt1010102Normalized" nil)))

  (defun mtl-intern-tree (tree)
    (cond ((null tree) nil)
          ((symbolp tree) (mtl-sym (symbol-name tree)))
          ((consp tree) (cons (mtl-intern-tree (car tree)) (mtl-intern-tree (cdr tree))))
          (t tree)))

  (defun mtl-derive-features (name kind caps)
    (let ((feats nil))
      (when caps
        (when (not (eq kind :stencil))
          (push :sampled feats))
        (when (member :filter caps) (push :filter feats))
        (when (member :color caps) (push :color feats))
        (when (member :blend caps) (push :blend feats))
        (when (member :write caps) (push :write feats))
        (when (member :msaa caps) (push :msaa feats))
        (when (member kind '(:depth :depth-stencil))
          (push :depth feats)
          (push :compare feats)))
      (when (assoc name *mtl-vertex-format-map* :test #'string=)
        (push :vertex feats))
      (nreverse feats)))

  (defun mtl-register-formats ()
    "register supported Metal pixel formats and vertex-only formats as core texel formats"
    (dolist (f *mtl-formats*)
      (let* ((name (car f))
             (plist (cdr f))
             (kind (getf plist :kind))
             (code (mtl-find-value name nil))
             (caps (gethash name *mtl-format-support*))
             (feats (mtl-derive-features name kind caps)))
        (when (and code feats)
          (let ((comp (assoc name *mtl-compressed-format-defs* :test #'string=))
                (plain (assoc name *mtl-pixel-format-defs* :test #'string=)))
            (cond (comp
                   (texfmt-register :name name :code code :host t
                                    :codec (second comp) :block (third comp)
                                    :channels (mtl-intern-tree (fourth comp))
                                    :props (list :features feats)))
                  (plain
                   (texfmt-register :name name :code code :host t
                                    :words (mtl-intern-tree (second plain))
                                    :channels (and (third plain) (mtl-intern-tree (third plain)))
                                    :props (list :features feats :stencil (fourth plain)))))))))
    ;; Register 3-component vertex formats (RGB8/RGB16/RGB32) that have MTLVertexFormat equivalents
    (dolist (v *mtl-vertex-format-map*)
      (let ((name (first v))
            (words (third v)))
        (when words
          (let ((code (mtl-find-value name nil)))
            (when (and code (null (texfmt-find name nil)))
              (texfmt-register :name name :code code :host t
                               :words (mtl-intern-tree words)
                               :props (list :features '(:vertex)))))))))

  (mtl-register-formats)

  (defun mtl-host-formats (feature)
    (remove-if-not (lambda (f) (and (tf-host f) (member feature (getf (tf-props f) :features))))
                   (reverse *texfmts*)))

  (defparameter *mtl-use-features*
    '((:texture . :sampled) (:texture-srgb . :sampled) (:shadow . :compare) (:vertex . :vertex)
      (:color . :color) (:depth . :depth)))

  (defvar *mtl-plans* (make-hash-table :test 'equal) "(code . use) -> plan or :none")

  (defun mtl-plan (guest use)
    "the cheapest Metal host plan of GUEST (a texfmt) for USE, or nil"
    (let* ((key (cons (tf-code guest) use))
           (p (gethash key *mtl-plans*)))
      (if p
          (and (not (eq p :none)) p)
          (let* ((hosts (mtl-host-formats (cdr (assoc use *mtl-use-features*))))
                 (swizzle (member use '(:texture :shadow :depth)))
                 (best nil) (best-cost 0))
            (dolist (h hosts)
              (let ((plan (texfmt-plan guest h :swizzle swizzle)))
                (when plan
                  (let ((c (+ (texfmt-cost plan)
                              (if (and (eq use :texture) (not (member :filter (getf (tf-props h) :features)))) 128 0)
                              (if (and (eq use :depth) (texfmt-field guest 's) (not (getf (tf-props h) :stencil)))
                                  256 0))))
                    (when (or (null best) (< c best-cost))
                      (setq best plan best-cost c))))))
            (setf (gethash key *mtl-plans*) (or best :none))
            best))))

  (defun mtl-guest-formats (use)
    "the guest formats that declare USE (:texture-srgb declares :texture)"
    (let ((declared (if (eq use :texture-srgb) :texture use)))
      (remove-if-not (lambda (f) (and (not (tf-host f)) (member declared (tf-usage f))))
                     (reverse *texfmts*))))

  (defun mtl-plan-transform (plan)
    (let ((tr (getf plan :transform)))
      (cond ((eq tr :copy) 0) ((eq tr :repack) 1) (t (second tr)))))

  (defun mtl-swizzle-code (s)
    (gfx-enum-code 'component-swizzle (intern (symbol-name s) :core))))

;;; ---- format primitives -----------------------------------------------------------------------------

(define-texfmt-texel)

(defgfxread texel ((format u32) (address u32))
  "the texel of guest format FORMAT at ADDRESS as a texture unit reads it: its canonical value"
  (texfmt-texel format address))

(defgfxread vertex-element ((format u32) (address u32))
  "the vertex attribute element of guest format FORMAT at ADDRESS: its canonical value"
  (texfmt-texel format address))

(defgfxread write-back ((format u32) (address u32))
  "a render target's pixel of guest surface format FORMAT, stored at ADDRESS, as the guest reads it back"
  (texfmt-texel format address))

;;; ---- run-time format macros ------------------------------------------------------------------------

(defmacro mtl-plan-case (code use fn &optional (otherwise 0))
  "a CASE over the guest codes of USE: (funcall FN guest plan) for each that has a Metal host plan"
  `(case ,code
     ,@(loop for g in (mtl-guest-formats use)
             for p = (mtl-plan g use)
             when p collect `(,(tf-code g) ,(funcall fn g p)))
     (otherwise ,otherwise)))

(defmacro mtl-format-of (code use)
  "the MTLPixelFormat that guest format CODE becomes for USE, 0 when none"
  `(mtl-plan-case ,code ,use ,(lambda (g p) (declare (ignore g)) (tf-code (getf p :host)))))

(defmacro mtl-format-transform (code use)
  "how guest bytes become host bytes: 0 copy, 1 repack, n swap every n bytes"
  `(mtl-plan-case ,code ,use ,(lambda (g p) (declare (ignore g)) (mtl-plan-transform p))))

(defmacro mtl-format-host-bytes (code use)
  "the bytes of a host block of guest format CODE's plan for USE"
  `(mtl-plan-case ,code ,use ,(lambda (g p) (declare (ignore g)) (texfmt-block-bytes (getf p :host)))))

(defmacro mtl-texture-channel-use (code use c)
  "the canonical component swizzle of the Metal texture view reading channel C (0..3 = r g b a) for USE"
  `(mtl-plan-case ,code ,use
                  ,(lambda (g p)
                     (let ((s (mapcar #'mtl-swizzle-code (texfmt-swizzle g p))))
                       `(case ,c (0 ,(first s)) (1 ,(second s)) (2 ,(third s)) (otherwise ,(fourth s)))))))

(defmacro mtl-texture-channel (code c)
  "the canonical component swizzle of the Metal texture view reading channel C (0..3 = r g b a)"
  `(mtl-texture-channel-use ,code :texture ,c))

(defmacro mtl-repack (code use reader writer)
  "one block of guest format CODE converted for USE into its Metal host format (repack plans only)"
  `(mtl-plan-case ,code ,use
                  ,(lambda (g p)
                     (if (eq (getf p :transform) :repack)
                         (texfmt-repack-form g p (lambda (n o) `(,reader ,n ,o))
                                             (lambda (n o v) `(,writer ,n ,o ,v)))
                         nil))
                  nil))

(defmacro mtl-srgb-format (mtlformat)
  "the sampled _sRGB sibling of MTLFORMAT, 0 for none"
  `(case ,mtlformat
     ,@(loop for f in *mtl-formats*
             for name = (first f)
             for srgb = (and (stringp name)
                             (or (let ((p (search "Unorm" name)))
                                   (and p (= (+ p 5) (length name))
                                        (concatenate 'string name "_sRGB")))
                                 (let ((p (search "_LDR" name)))
                                   (and p (= (+ p 4) (length name))
                                        (concatenate 'string (subseq name 0 p) "_sRGB")))
                                 (let ((p (search "_RGBA" name)))
                                   (and p (= (+ p 5) (length name))
                                        (concatenate 'string name "_sRGB")))))
             for base = (and srgb (multiple-value-list (mtl-find-value name nil)))
             for sib = (and srgb (multiple-value-list (mtl-find-value srgb nil)))
             when (and base (first base) sib (first sib))
               collect `(,(first base) ,(first sib)))
     (otherwise 0)))

(defmacro mtl-depth-format-p (mtlformat)
  "is MTLFORMAT a depth or depth/stencil pixel format?"
  `(case ,mtlformat
     (,(mapcar #'mtl-find-value
               '("MTLPixelFormatDepth16Unorm" "MTLPixelFormatDepth32Float"
                 "MTLPixelFormatDepth24Unorm_Stencil8" "MTLPixelFormatDepth32Float_Stencil8"))
      t)
     (otherwise nil)))

(defmacro mtl-vertex-format-of (mtl-pixel-format)
  "the MTLVertexFormat corresponding to a :vertex MTLPixelFormat, 0 (Invalid) when none"
  `(case ,mtl-pixel-format
     ,@(loop for v in *mtl-vertex-format-map*
             for pcode = (mtl-find-value (first v) nil)
             for vcode = (mtl-find-value (second v) nil)
             when (and pcode vcode)
               collect `(,pcode ,vcode))
     (otherwise 0)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun mtl-format-report (&optional (stream *standard-output*))
    "every guest format's Metal plan per use: host, transform, cost, view swizzle"
    (dolist (use '(:texture :shadow :vertex :color :depth))
      (dolist (g (mtl-guest-formats use))
        (let ((p (mtl-plan g use)))
          (format stream "~(~A~) ~(~A~) #x~X -> ~A~%" use (tf-name g) (tf-code g)
                  (if p
                      (format nil "~A ~(~S~) cost ~A~@[ swizzle ~(~{~A~^ ~}~)~]"
                              (tf-name (getf p :host)) (getf p :transform) (texfmt-cost p)
                              (and (member use '(:texture :shadow)) (texfmt-swizzle g p)))
                      "none")))))))
