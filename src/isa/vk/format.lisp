;;;; format.lisp - Vulkan's formats as core texel formats, and every guest format lowered to them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The host side of the format match (src/core/texfmt.lisp). Each VkFormat
;;;; of the registry's <formats> (gen/formats.lisp) becomes a core texel
;;;; format whose code is its VkFormat value:
;;;;
;;;;   packed            one little-endian word, components most significant first
;;;;   not packed        one word per component, in memory order
;;;;   block-compressed  a codec named by the class ("BC1_RGBA", "BC2", "BC3", ...)
;;;;   depth/stencil     what a buffer copy of the depth aspect holds (the
;;;;                     spec's "Depth/stencil formats" of buffer-image copies):
;;;;                     D16 a 16-bit word, D24_UNORM_S8_UINT and X8_D24 a
;;;;                     32-bit word with D in bits 0..23, D32 (with S8 or
;;;;                     not) a float; the stencil aspect is not uploaded.
;;;;                     A guest format with a stencil and no depth (the
;;;;                     GPU's S8) is planned on the stencil aspect of a
;;;;                     depth/stencil format: one byte a texel (the same
;;;;                     section; VK-DEPTH-PLAN), as [SCARLETNX]'s
;;;;                     vk_zt_format and surface.c (stencil_alone) take it
;;;;
;;;; The features come from the build's device (<build>/gen/vkformats.lisp,
;;;; XSPE_VK_LIMITS=device). A spec build has no such table: it takes
;;;; *VK-SPEC-FORMAT-SUPPORT*, the formats and features the Vulkan 1.3
;;;; specification requires of every device (its "Required Format Support"
;;;; tables, the conservative subset: one depth format, no BC).
;;;;
;;;; A build without its device's format table (XSPE_VK_LIMITS=spec, profile or
;;;; dynamic) adds the block-compressed formats
;;;; (BC, ASTC LDR, ETC2/EAC) as optional host formats: the device's native format is
;;;; always preferred. A codec guest format then has two plans, its native
;;;; one on an optional format and its decode plan, and the presenter picks
;;;; one when it opens, by the format features the run's device reports
;;;; (*VK-FORMAT-ON*, filled by present-pick-formats, src/present/frame.lisp).
;;;; A device build plans on what its device has, native first, and checks nothing.
;;;;
;;;; Left out: multi-planar and chroma-subsampled formats, and ASTC HDR.
;;;; Each format carries the build's GPU model's features
;;;; (support/<model>.lisp, vk-format-feature-p).
;;;;
;;;; Then every guest format registered before this file (a guest ISA's,
;;;; such as src/isa/rsx/format.lisp) is matched, for each use it declares,
;;;; against the host formats that have the feature the use needs:
;;;;
;;;;   :texture  :sampled; a view swizzle is allowed; no :filter costs 128
;;;;   :shadow   :compare (a depth format sampled with a depth compare)
;;;;   :vertex   :vertex; identity component order (vertex input has no swizzle)
;;;;   :color    :color; identity order (a render target's channels are the shader's outputs)
;;;;   :depth    :depth; a guest format with stencil (a field s) and a host without costs 256;
;;;;             a plan on a stencil aspect costs its format's bytes (the smaller image first)
;;;;
;;;; and the cheapest plan (TEXFMT-SELECT) is kept. The run-time forms
;;;; below expand to a CASE over the guest codes, built from those plans:
;;;; nothing is decided at run time but which code a register holds.
;;;;
;;;;   (vk-format-of code :texture)       the VkFormat (0: no host format)
;;;;   (vk-format-transform code :vertex) 0 copy, 1 repack, n: swap every n bytes
;;;;   (vk-format-host-bytes code use)    bytes of a host block
;;;;   (vk-texture-channel code c)        the component swizzle (canonical) that
;;;;                                      reads the format's channel C (0..3 = r g b a)
;;;;   (vk-srgb-format vkformat)          its _SRGB sibling, sampled; 0 for none
;;;;   (vk-repack code use reader writer) one block converted: (reader bytes offset)
;;;;                                      reads a guest word, (writer bytes offset value)
;;;;                                      writes a host word; macros of the caller

(in-package :isa.vk)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defparameter *vk-spec-format-support*
    (let ((rt '(:sampled :filter :color :blend :transfer-dst :transfer-src))
          (st '(:sampled :filter :transfer-dst :transfer-src))
          (ft '(:sampled :color :transfer-dst :transfer-src))
          (vx '(:vertex)))
      (append
       (mapcar (lambda (n) (cons n rt))
               '("VK_FORMAT_R8_UNORM" "VK_FORMAT_R8G8_UNORM" "VK_FORMAT_R8G8B8A8_UNORM" "VK_FORMAT_R8G8B8A8_SRGB"
                 "VK_FORMAT_B8G8R8A8_UNORM" "VK_FORMAT_B8G8R8A8_SRGB" "VK_FORMAT_R5G6B5_UNORM_PACK16"
                 "VK_FORMAT_A2B10G10R10_UNORM_PACK32" "VK_FORMAT_R16_SFLOAT" "VK_FORMAT_R16G16_SFLOAT"
                 "VK_FORMAT_R16G16B16A16_SFLOAT"))
       (mapcar (lambda (n) (cons n st))
               '("VK_FORMAT_R8_SNORM" "VK_FORMAT_R8G8_SNORM" "VK_FORMAT_R8G8B8A8_SNORM"
                 "VK_FORMAT_B4G4R4A4_UNORM_PACK16" "VK_FORMAT_A1R5G5B5_UNORM_PACK16"
                 "VK_FORMAT_B10G11R11_UFLOAT_PACK32"))
       (mapcar (lambda (n) (cons n ft))
               '("VK_FORMAT_R32_SFLOAT" "VK_FORMAT_R32G32_SFLOAT" "VK_FORMAT_R32G32B32A32_SFLOAT"))
       '(("VK_FORMAT_D16_UNORM" :sampled :compare :depth :transfer-dst :transfer-src))
       (mapcar (lambda (n) (cons n vx))
               '("VK_FORMAT_R8_UNORM" "VK_FORMAT_R8G8_UNORM" "VK_FORMAT_R8G8B8A8_UNORM"
                 "VK_FORMAT_R8_SNORM" "VK_FORMAT_R8G8_SNORM" "VK_FORMAT_R8G8B8A8_SNORM"
                 "VK_FORMAT_R16_SFLOAT" "VK_FORMAT_R16G16_SFLOAT" "VK_FORMAT_R16G16B16A16_SFLOAT"
                 "VK_FORMAT_R32_SFLOAT" "VK_FORMAT_R32G32_SFLOAT" "VK_FORMAT_R32G32B32_SFLOAT"
                 "VK_FORMAT_R32G32B32A32_SFLOAT"))))
    "(format feature ...) of every Vulkan 1.3 device: the spec build's format table")

  (defparameter *vk-spec-one-of*
    '(("VK_FORMAT_D24_UNORM_S8_UINT" "VK_FORMAT_D32_SFLOAT_S8_UINT")
      ("VK_FORMAT_X8_D24_UNORM_PACK32" "VK_FORMAT_D32_SFLOAT"))
    "the spec's \"one of\" groups of depth attachments (Vulkan 1.3, Required Format Support):
     every device attaches at least one format of each, the spec does not say which. A spec
     build plans a guest depth format that has no plan on each of a group's formats, and the
     presenter takes the first one the device has when it opens (*VK-DEPTH-PICK*)")

  (unless *vk-format-support*
    (setq *vk-format-support* (make-hash-table :test 'equal))
    (dolist (f *vk-spec-format-support*)
      (setf (gethash (car f) *vk-format-support*) (append (gethash (car f) *vk-format-support*) (cdr f))))
    (setf (gethash :model *vk-format-support*) "spec"))

  (defun vk-format-kind (numeric)
    (intern (string-upcase numeric) :isa.vk))

  (defun vk-format-codec (plist)
    "the codec spec (name block channels) if PLIST is a block-compressed or shared-exponent format, or nil"
    (let* ((comp (getf plist :compressed))
           (cls (getf plist :class))
           (comps (getf plist :components))
           (packed (getf plist :packed))
           (num (third (first comps)))
           (chans (mapcar (lambda (c d)
                            (if (find c comps :key #'first :test #'string=)
                                (intern c :isa.vk) d))
                          '("R" "G" "B" "A") '(0 0 0 1))))
      (cond ((and comp (member comp '("BC" "ASTC LDR" "ETC2" "EAC") :test #'string=))
             (let ((ext (getf plist :extent)))
               (list (cond ((and (string= cls "BC4") (string= num "SNORM")) "BC4_SNORM")
                           ((and (string= cls "BC5") (string= num "SNORM")) "BC5_SNORM")
                           ((and (string= cls "EAC_R") (string= num "SNORM")) "EAC_R_SNORM")
                           ((and (string= cls "EAC_RG") (string= num "SNORM")) "EAC_RG_SNORM")
                           ((string= cls "BC6H") (if (string= num "SFLOAT") "BC6H_SF16" "BC6H_UF16"))
                           (t cls))
                     (list (first ext) (second ext) (getf plist :block-size))
                     chans)))
            ((and packed (= (getf plist :texels 0) 1)
                  (let ((sum (reduce #'+ (mapcar #'second comps))))
                    (and (< sum packed) (= (length comps) 3)
                         (every (lambda (c) (string= (third c) "UFLOAT")) comps))))
             (list (format nil "E~D~{~A~D~}" (- packed (reduce #'+ (mapcar #'second comps)))
                           (mapcan (lambda (c) (list (first c) (second c))) comps))
                   (list 1 1 (getf plist :block-size))
                   chans)))))

  (defun vk-format-words (name plist)
    "the words of a registry format as the core describes them, or nil to leave it out"
    (let* ((comps (getf plist :components))
           (packed (getf plist :packed))
           (field (lambda (c) (list (intern (first c) :isa.vk) (second c) (vk-format-kind (third c))))))
      (cond ((or (getf plist :chroma) (some #'fourth comps) (vk-format-codec plist)) nil)
            ((string= name "VK_FORMAT_D24_UNORM_S8_UINT")
             (list (list 32 (list (intern "X" :isa.vk) 8 'unorm) (list (intern "D" :isa.vk) 24 'unorm))))
            ((string= name "VK_FORMAT_D32_SFLOAT_S8_UINT")
             (list (list 32 (list (intern "D" :isa.vk) 32 'sfloat))))
            ((some (lambda (c) (string= (first c) "S")) comps) nil)  ; S8_UINT: stencil only
            (packed
             (let ((sum (reduce #'+ (mapcar #'second comps))))
               (cond ((= sum packed) (list (cons packed (mapcar field comps))))
                     ((string= (getf plist :class) "D24")         ; X8_D24: D in the low 24 bits
                      (list (list* packed (list (intern "X" :isa.vk) (- packed sum) 'unorm) (mapcar field comps))))
                     (t nil))))                                  ; R10X6..., one component per word
            ((every (lambda (c) (and (integerp (second c)) (= 0 (mod (second c) 8)))) comps)
             (mapcar (lambda (c) (list (second c) (funcall field c))) comps))
            (t nil))))

  (defparameter *vk-optional-plain-formats*
    '("VK_FORMAT_R16_UNORM")
    "uncompressed VkFormats not required by the Vulkan 1.3 spec that most devices support natively")

  (defun vk-optional-format-p (name plist features)
    "in a build without its device's format table (spec, a profile, dynamic), is a registry format
     (NAME, PLIST) with the build's FEATURES one the run's device may have: a BC, ASTC LDR, or
     ETC2/EAC format, or an optional uncompressed format (*VK-OPTIONAL-PLAIN-FORMATS*)"
    (and (equal (gethash :model *vk-format-support*) "spec") (null features)
         (or (member (getf plist :compressed) '("BC" "ASTC LDR" "ETC2" "EAC") :test #'equal)
             (member name *vk-optional-plain-formats* :test #'string=))
         t))

  (defun vk-optional-feature-key (plist)
    "the VkPhysicalDeviceFeatures member name enabling optional compressed format PLIST, or nil"
    (let ((comp (getf plist :compressed)))
      (cond ((string= comp "BC") "textureCompressionBC")
            ((string= comp "ASTC LDR") "textureCompressionASTC_LDR")
            ((or (string= comp "ETC2") (string= comp "EAC")) "textureCompressionETC2"))))

  (defun vk-extension-formats ()
    "name -> T of the registry's formats that no core version up to the build's has: VK_FORMAT_A8_UNORM (1.4, or
     VK_KHR_maintenance5). A device's driver reports them, and an image of one is not allowed until the device is
     made with the extension, which the presenter does not do"
    (let ((out (make-hash-table :test 'equal)))
      (flet ((each (core fn)
               (dolist (p *vk-providers*)
                 (when (eq core (and (vk-core-provider-p (first p)) t))
                   (dolist (n (getf (second p) :provides))
                     (when (and (> (length n) 10) (string= n "VK_FORMAT_" :end1 10)) (funcall fn n)))))))
        (each nil (lambda (n) (setf (gethash n out) t)))
        (each t (lambda (n) (remhash n out))))
      out))

  (defun vk-register-formats (&aux (extension (vk-extension-formats)))
    "every usable registry format of the build's core version as a host texel format"
    (dolist (f (remove-if (lambda (f) (gethash (car f) extension)) *vk-formats*))
      (let* ((name (car f)) (plist (cdr f)) (code (vk-find-value name nil))
             (codec (vk-format-codec plist))
             (features (remove-if-not (lambda (k) (vk-format-feature-p name k))
                                      '(:sampled :filter :compare :color :blend :depth :transfer-dst
                                        :transfer-src :vertex)))
             (optional (vk-optional-format-p name plist features)))
        (when code
          (if codec
              (texfmt-register :name name :code code :host t :codec (first codec)
                               :block (second codec) :channels (third codec)
                               :props (if optional
                                          (list :features '(:sampled :filter :transfer-dst :transfer-src)
                                                :optional t
                                                :feature-key (vk-optional-feature-key plist))
                                          (list :features features)))
              (let ((words (vk-format-words name plist)))
                (when words
                  (texfmt-register :name name :code code :host t :words words
                                   :props (list :features (if optional
                                                              '(:sampled :filter :transfer-dst :transfer-src)
                                                              features)
                                                :optional optional
                                                :stencil (and (find "S" (getf plist :components)
                                                                    :key #'first :test #'string=)
                                                              t)
                                                :bytes (getf plist :block-size))))))))))

  (vk-register-formats)

  (defun vk-host-formats (feature)
    (remove-if-not (lambda (f)
                     (let ((nm (string (tf-name f))))
                       (and (tf-host f)
                            (not (getf (tf-props f) :optional))
                            (>= (length nm) 10)
                            (string= nm "VK_FORMAT_" :end1 10)
                            (member feature (getf (tf-props f) :features)))))
                   (reverse *texfmts*)))

  (defparameter *vk-use-features*
    '((:texture . :sampled) (:shadow . :compare) (:vertex . :vertex) (:color . :color) (:depth . :depth)))

  (defvar *vk-plans* (make-hash-table :test 'equal) "(code . use) -> plan or :none")

  (defparameter *vk-stencil-aspect*
    (make-texfmt :name "the stencil aspect" :code 0 :words '((8 (s 8 uint))) :block '(1 1 1)
                 :channels '(s 0 0 1) :host t)
    "what a buffer copy of the stencil aspect of a depth/stencil format holds: one byte a texel, the
     stencil (Vulkan 1.3, \"Depth/stencil formats\" of buffer-image copies: VK_FORMAT_S8_UINT). Not
     registered: it is no format of its own")

  (defun vk-depth-plan (guest host)
    "GUEST's plan on HOST for the use :depth: on the depth aspect (HOST's words); for a guest with
     a stencil and no depth (the GPU's S8), on the stencil aspect of a HOST with one, the plan's
     :aspect :stencil. Nil when there is none"
    (if (and (texfmt-field guest 's) (not (texfmt-field guest 'd)))
        (and (getf (tf-props host) :stencil)
             (let ((p (texfmt-plan guest *vk-stencil-aspect* :swizzle t)))
               (and p (list* :host host :aspect :stencil (cddr p)))))
        (texfmt-plan guest host :swizzle t)))

  (defun vk-plan-over (guest use hosts)
    "the cheapest plan of GUEST (a texfmt) for USE over the host formats HOSTS, or nil. A plan on
     a stencil aspect costs its format's bytes more: of the formats that hold the same stencil,
     the smaller image (D24_UNORM_S8_UINT before D32_SFLOAT_S8_UINT, [SCARLETNX] vk_zt_format's
     order)"
    (let ((swizzle (member use '(:texture :shadow :depth)))
          (guest-ds (or (texfmt-field guest 'd) (texfmt-field guest 's)))
          (best nil) (best-cost 0))
      (dolist (h hosts best)
        ;; Never plan a non-depth/non-stencil guest colour format onto a depth/stencil host format:
        ;; depth images cannot be created as 3D textures or sampled with colour aspects.
        (unless (and (not guest-ds) (or (texfmt-field h 'd) (texfmt-field h 's) (getf (tf-props h) :stencil)))
          (let ((plan (if (eq use :depth) (vk-depth-plan guest h) (texfmt-plan guest h :swizzle swizzle))))
            (when plan
              (let ((c (+ (texfmt-cost plan)
                          (if (and (eq use :texture) (not (member :filter (getf (tf-props h) :features)))) 128 0)
                          (if (and (texfmt-field guest 'd) (not (texfmt-field h 'd))) 512 0)
                          (if (and (member use '(:depth :texture :shadow))
                                   (texfmt-field guest 's) (not (getf (tf-props h) :stencil)))
                              256 0)
                          (if (eq (getf plan :aspect) :stencil) (getf (tf-props h) :bytes 0) 0))))
                (when (or (null best) (< c best-cost))
                  (setq best plan best-cost c)))))))))

  (defun vk-plan (guest use)
    "the cheapest host plan of GUEST (a texfmt) for USE, or nil"
    (let* ((key (cons (tf-code guest) use)) (p (gethash key *vk-plans*)))
      (if p
          (and (not (eq p :none)) p)
          (let ((best (vk-plan-over guest use (vk-host-formats (cdr (assoc use *vk-use-features*))))))
            (setf (gethash key *vk-plans*) (or best :none))
            best))))

  (defun vk-optional-hosts ()
    "the optional host formats (a dynamic build's BC, ASTC LDR, and ETC2/EAC), in registry order: their
     index is their place in *VK-FORMAT-ON*"
    (remove-if-not (lambda (f) (and (tf-host f) (getf (tf-props f) :optional))) (reverse *texfmts*)))

  (defun vk-optional-plan (guest use)
    "a dynamic build's native plan of GUEST for USE :texture on an optional host format, when it has
     no mandatory plan or an optional host format is cheaper than its mandatory repack fallback; nil
     otherwise. Taken at run time when the device has the format (VK-FORMAT-OF), else the mandatory
     or decode plan"
    (when (eq use :texture)
      (let ((base (vk-plan guest use)))
        (when (or (null base) (eq (getf base :transform) :repack))
          (let* ((key (cons (tf-code guest) :optional)) (p (gethash key *vk-plans*)))
            (if p
                (and (not (eq p :none)) p)
                (let* ((cand (vk-plan-over guest use (vk-optional-hosts)))
                       (best (and cand (or (null base) (< (texfmt-cost cand) (texfmt-cost base))) cand)))
                  (setf (gethash key *vk-plans*) (or best :none))
                  best)))))))

  (defun vk-optional-index (plan)
    "the place in *VK-FORMAT-ON* of an optional plan's host format"
    (position (getf plan :host) (vk-optional-hosts)))

  (defun vk-depth-alternatives (g)
    "guest depth format G's plans on the formats of the first \"one of\" group that has one:
     (group (index plan) ...), in a spec build when G has no plan; else nil"
    (when (and (equal (gethash :model *vk-format-support*) "spec") (null (vk-plan g :depth)))
      (loop for grp in *vk-spec-one-of* for gi from 0
            for alts = (loop for name in grp for ai from 0
                             for h = (texfmt-find name nil)
                             for p = (and h (vk-depth-plan g h))
                             when p collect (list ai p))
            when alts return (cons gi alts))))

  (defun vk-decode-plan (guest use)
    "when GUEST is a codec format with no native host plan, the cheapest host plan for its decoded texels, or nil"
    (let ((dec (and (null (vk-plan guest use)) (texfmt-decode-texfmt guest))))
      (when dec
        (let ((hosts (remove-if (lambda (h)
                                  (and (not (texfmt-field dec 'd))
                                       (find "D" (texfmt-fields h) :key (lambda (fl) (symbol-name (first fl)))
                                                                   :test #'string=)))
                                (vk-host-formats (cdr (assoc use *vk-use-features*)))))
              (swizzle (member use '(:texture :shadow :depth)))
              (best nil) (best-cost 0))
          (dolist (h hosts best)
            (let ((plan (or (texfmt-plan dec h :swizzle nil)
                            (and swizzle (texfmt-plan dec h :swizzle t)))))
              (when plan
                (let ((c (+ (texfmt-cost plan)
                            (if (and (eq use :texture) (not (member :filter (getf (tf-props h) :features)))) 128 0))))
                  (when (or (null best) (< c best-cost))
                    (setq best plan best-cost c))))))))))

  (defun vk-guest-formats (use)
    "the guest formats that declare USE"
    (remove-if-not (lambda (f) (and (not (tf-host f)) (member use (tf-usage f)))) (reverse *texfmts*)))

  (defun vk-plan-transform (plan)
    (let ((tr (getf plan :transform)))
      (cond ((eq tr :copy) 0) ((eq tr :repack) 1) (t (second tr)))))

  (defun vk-swizzle-code (s)
    (gfx-enum-code 'component-swizzle (intern (symbol-name s) :core))))

;;; ---- the run-time forms ---------------------------------------------------------------------------

;;; ---- the format primitives -------------------------------------------------------------------
;;; Every format is registered now (the guests' before this file, the
;;; hosts' above): the graphics machine's format primitives get their
;;; meaning, the canonical value of a texel (src/core/texfmt.lisp). Each is
;;; matched per format at build time by VK-PLAN for its uses (VK-OP-PLAN,
;;; cost.lisp): texel for :texture and :shadow, vertex-element for :vertex,
;;; write-back (a target's pixel as the guest reads it back) for :color and
;;; :depth. tests/isa/vk/fmtdiff.lisp runs every plan against the meaning.

(define-texfmt-texel)

(defgfxread texel ((format u32) (address u32))
  "the texel of guest format FORMAT at ADDRESS as a texture unit reads it: its canonical value"
  (texfmt-texel format address))

(defgfxread vertex-element ((format u32) (address u32))
  "the vertex attribute element of guest format FORMAT at ADDRESS: its canonical value"
  (texfmt-texel format address))

(defun texel-at (format address pitch width height i j)
  "the canonical value of texel (I, J) of a linear texture, both wrapped (repeat)"
  (declare (type u32 format address pitch width height) (type (signed-byte 32) i j))
  (texfmt-texel format (wrap 32 (+ address (* (mod j height) pitch) (* (mod i width) (texfmt-texel-bytes format))))))

(defun texel-coordinate (c size)
  "the texel space coordinate of the normalized coordinate C (single-float bits) on SIZE texels,
   less half a texel (where linear filtering's four texels start) -> its bits"
  (declare (type u32 c size))
  (fsub :f32 :rne (fmul :f32 :rne c (int-to-f :f32 :rne size)) (fconst :f32 0.5)))

(defgfxread sample-nearest ((format u32) (address u32) (pitch u32) (width u32) (height u32) (u u32) (v u32))
  "a linear texture of FORMAT at ADDRESS (PITCH bytes a row, WIDTH x HEIGHT texels) sampled at the
   normalized coordinates U V (single-float bits) with the nearest filter, repeated: the texel
   whose square holds the point"
  (texel-at format address pitch width height
            (fcvt-to-int :f32 :rdn (fmul :f32 :rne u (int-to-f :f32 :rne width)) -1073741824 1073741823)
            (fcvt-to-int :f32 :rdn (fmul :f32 :rne v (int-to-f :f32 :rne height)) -1073741824 1073741823)))

(defgfxread sample-linear ((format u32) (address u32) (pitch u32) (width u32) (height u32) (u u32) (v u32)
                           (bits u8))
  "the same texture sampled with the linear filter: the four texels around the point weighted by
   its position among their centres, each weight's fraction rounded to BITS bits as Vulkan allows
   (subTexelPrecisionBits: the spec's 4 for 1.3, 8 for 1.4) -> each channel
   (1-a)(1-b) t00 + a(1-b) t10 + (1-a)b t01 + ab t11, in single floats"
  (let* ((x (texel-coordinate u width)) (y (texel-coordinate v height))
         (i (fcvt-to-int :f32 :rdn x -1073741824 1073741823))
         (j (fcvt-to-int :f32 :rdn y -1073741824 1073741823))
         (steps (int-to-f :f32 :rne (ash 1 bits)))
         (a (fdiv :f32 :rne (fround-int :f32 :rne (fmul :f32 :rne (fsub :f32 :rne x (int-to-f :f32 :rne i)) steps)) steps))
         (b (fdiv :f32 :rne (fround-int :f32 :rne (fmul :f32 :rne (fsub :f32 :rne y (int-to-f :f32 :rne j)) steps)) steps))
         (na (fsub :f32 :rne (fconst :f32 1.0) a)) (nb (fsub :f32 :rne (fconst :f32 1.0) b))
         (t00 (texel-at format address pitch width height i j))
         (t10 (texel-at format address pitch width height (+ i 1) j))
         (t01 (texel-at format address pitch width height i (+ j 1)))
         (t11 (texel-at format address pitch width height (+ i 1) (+ j 1))))
    (fmap (p q r s)
          (fadd :f32 :rne
                (fadd :f32 :rne (fmul :f32 :rne (fmul :f32 :rne na nb) p) (fmul :f32 :rne (fmul :f32 :rne a nb) q))
                (fadd :f32 :rne (fmul :f32 :rne (fmul :f32 :rne na b) r) (fmul :f32 :rne (fmul :f32 :rne a b) s)))
          t00 t10 t01 t11)))

;;; ---- a draw's unit as the bilinear shape assumes it ----------------------------------------------
;;; The bilinear shape takes four nearest
;;; samples at texel centres, weighted by hand, for one linear sample of
;;; the same unit. Its check holds on the meanings above: a repeated 2D
;;; texture of UNORM channels, as large as the program says, each tap the
;;; texel as its format decodes it. A draw holds it when its unit is that:
;;; GFX-BILINEAR-REFUSAL names the first condition it breaks. What is done
;;; to a tap stays allowed where it is affine, as a weighted sum is: the
;;; swizzle and BX2 (x * 2 - 1); the rest refuses.

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defparameter *bilinear-refusals*
    '((:kind "not an enabled 2D texture")
      (:format "a format not wholly UNORM (float, depth, signed, integer, block-compressed)")
      (:size "a size other than the program's")
      (:mipmaps "more than one mipmap level")
      (:filter "a filter other than nearest")
      (:address "an address mode other than repeat, the one the sampling meanings describe")
      (:border "border texels")
      (:compare "a depth compare")
      (:unnormalized "unnormalized coordinates")
      (:signed "channels read as signed")
      (:srgb "sRGB channels (a device may convert them after filtering)")
      (:alpha-kill "alpha kill")
      (:zero-discard "texels stored as 0 discarded"))
    "why a draw's unit cannot take the bilinear shape, in GFX-BILINEAR-REFUSAL's order: (reason
     text), the code of the k-th k + 1")

  (defun texfmt-unorm-codes ()
    "the codes of the plain formats (no codec) whose every channel is a UNORM field or a
     constant, none of them a depth or stencil field"
    (loop for f in core::*texfmts*
          for ch = (core::texfmt-meaning-channels f)
          when (and (null (core::tf-codec f)) (core::texfmt-texel-form f 'ea) (some #'symbolp ch)
                    (every (lambda (c)
                             (or (eql c 0) (eql c 1)
                                 (and (not (member (symbol-name c) '("D" "S") :test #'string=))
                                      (string= (symbol-name (third (core::texfmt-field f c))) "UNORM"))))
                           ch))
            collect (core::tf-code f))))

(defmacro bilinear-refusal (reason)
  "the code of REASON (*BILINEAR-REFUSALS*)"
  (+ 1 (position reason *bilinear-refusals* :key #'first)))

(defmacro define-texfmt-unorm-p ()
  `(defun texfmt-unorm-p (code)
     "1 when every channel of format CODE is a UNORM field or a constant (TEXFMT-UNORM-CODES)"
     (declare (type u32 code))
     (case code (,(texfmt-unorm-codes) 1) (otherwise 0))))
(define-texfmt-unorm-p)

(defun gfx-bilinear-refusal (g unit width height)
  "0 when unit UNIT of the draw's state G samples as the bilinear shape assumes, for a program
   whose texture is WIDTH x HEIGHT texels (single-float bits); else the code of the first
   condition it breaks (BILINEAR-REFUSAL)"
  (declare (type gfx g) (type u8 unit) (type u32 width height))
  (let ((control (gfx-ref g texture unit control)))
    (cond ((or (= (gfx-ref g texture unit enable) 0)
               (/= (gfx-ref g texture unit kind) (gfx-code texture-kind d2)))
           (bilinear-refusal :kind))
          ((= (texfmt-unorm-p (gfx-ref g texture unit format)) 0) (bilinear-refusal :format))
          ((or (/= width (int-to-f :f32 :rne (gfx-ref g texture unit width)))
               (/= height (int-to-f :f32 :rne (gfx-ref g texture unit height))))
           (bilinear-refusal :size))
          ((and (> (gfx-ref g texture unit levels) 1)
                (/= (gfx-ref g sampler unit mipmap-mode) (gfx-code mipmap-mode none)))
           (bilinear-refusal :mipmaps))
          ((or (/= (gfx-ref g sampler unit min-filter) (gfx-code filter nearest))
               (/= (gfx-ref g sampler unit mag-filter) (gfx-code filter nearest)))
           (bilinear-refusal :filter))
          ((or (/= (gfx-ref g sampler unit address-u) (gfx-code address-mode repeat))
               (/= (gfx-ref g sampler unit address-v) (gfx-code address-mode repeat)))
           (bilinear-refusal :address))
          ((= (gfx-ref g texture unit border) 1) (bilinear-refusal :border))
          ((= (gfx-ref g sampler unit compare-enable) 1) (bilinear-refusal :compare))
          ;; CONTROL: the presenter's (src/present/README.md, present-texture-control)
          ((or (= (gfx-ref g texture unit unnormalized) 1) (= (ldb (byte 1 12) control) 1))
           (bilinear-refusal :unnormalized))
          ((/= (ldb (byte 4 4) control) 0) (bilinear-refusal :signed))
          ((or (/= (gfx-ref g texture unit srgb) 0) (/= (ldb (byte 4 8) control) 0)) (bilinear-refusal :srgb))
          ((= (ldb (byte 1 13) control) 1) (bilinear-refusal :alpha-kill))
          ((= (gfx-ref g texture unit zero-discard) 1) (bilinear-refusal :zero-discard))
          (t 0))))

(defgfxread write-back ((format u32) (address u32))
  "a render target's pixel of guest surface format FORMAT, stored at ADDRESS, as the guest
   reads it back: its canonical value"
  (texfmt-texel format address))

(defmacro vk-plan-case (code use fn &optional (otherwise 0))
  "a CASE over the guest codes of USE: (funcall FN guest plan) for each that has a host plan (in a
   dynamic build also a native plan on an optional format, chosen at run time by *VK-FORMAT-ON*)"
  `(case ,code
     ,@(loop for g in (vk-guest-formats use)
             for p = (vk-plan g use)
             for o = (vk-optional-plan g use)
             when (and p o)
               collect (let ((po (funcall fn g o)) (pp (funcall fn g p)))
                         `(,(tf-code g) ,(if (equal po pp)
                                             pp
                                             `(if (= (aref *vk-format-on* ,(vk-optional-index o)) 1) ,po ,pp))))
             else when (or p o)
               collect `(,(tf-code g) ,(funcall fn g (or p o))))
     (otherwise ,otherwise)))

;; a dynamic build's optional host formats (VK-OPTIONAL-HOSTS) the run's device has: 1 each, 0 until the
;; presenter has looked (present-pick-formats) or when the device lacks it. Never read in a baked build
(defmacro define-vk-format-on ()
  (let ((n (max 1 (length (vk-optional-hosts)))))
    `(progn
       (declaim (type (simple-array (unsigned-byte 8) (,n)) *vk-format-on*))
       (defparameter *vk-format-on* (make-array ,n :element-type '(unsigned-byte 8) :initial-element 0)))))
(define-vk-format-on)

;; the format of each \"one of\" group (*VK-SPEC-ONE-OF*) the device has: its index, #xFF until
;; the presenter has picked (present-open) or when the device has none of them; *VK-DEPTH-HAS*
;; holds the bitmask of every supported format in each group for guests that accept only one
(declaim (type (simple-array (unsigned-byte 8) (2)) *vk-depth-pick* *vk-depth-has*))
(defparameter *vk-depth-pick* (make-array 2 :element-type '(unsigned-byte 8) :initial-element #xFF))
(defparameter *vk-depth-has* (make-array 2 :element-type '(unsigned-byte 8) :initial-element 0))

(defmacro vk-format-of (code use)
  "the VkFormat that guest format CODE becomes for USE, 0 when there is none; for a depth
   format a spec build planned on a \"one of\" group, the one the presenter picked"
  `(case ,code
     ,@(loop for g in (vk-guest-formats use)
             for p = (vk-plan g use)
             for o = (vk-optional-plan g use)
             when (and p o)
               collect `(,(tf-code g) (if (= (aref *vk-format-on* ,(vk-optional-index o)) 1)
                                          ,(tf-code (getf o :host))
                                          ,(tf-code (getf p :host))))
             else when p
               collect `(,(tf-code g) ,(tf-code (getf p :host)))
             else when o
               collect `(,(tf-code g) (if (= (aref *vk-format-on* ,(vk-optional-index o)) 1)
                                          ,(tf-code (getf o :host))
                                          0)))
     ,@(when (eq use :depth)
         (loop for g in (vk-guest-formats :depth)
               for alt = (vk-depth-alternatives g)
               when alt
                 collect `(,(tf-code g)
                           (case (aref *vk-depth-pick* ,(car alt))
                             ,@(mapcar (lambda (a) `(,(first a) ,(tf-code (getf (second a) :host)))) (cdr alt))
                             (otherwise
                              (cond ,@(mapcar (lambda (a)
                                                `((logbitp ,(first a) (aref *vk-depth-has* ,(car alt)))
                                                  ,(tf-code (getf (second a) :host))))
                                              (cdr alt))
                                    (t 0)))))))
     (otherwise 0)))

(defmacro vk-bc7-supported-p ()
  "non-nil when the host Vulkan device supports sampled VK_FORMAT_BC7_UNORM_BLOCK"
  (let ((idx (position "VK_FORMAT_BC7_UNORM_BLOCK" (vk-optional-hosts) :key #'tf-name :test #'string=)))
    (cond ((vk-format-feature-p "VK_FORMAT_BC7_UNORM_BLOCK" :sampled) t)
          (idx `(= (aref *vk-format-on* ,idx) 1))
          (t nil))))

(defmacro vk-decode-format-of (code)
  "the fallback VkFormat for a codec guest format CODE when the host lacks native support (0 for none)"
  `(case ,code
     ,@(loop for g in (vk-guest-formats :texture)
             for p = (vk-decode-plan g :texture)
             when p collect `(,(tf-code g) ,(tf-code (getf p :host))))
     (otherwise 0)))

(defmacro vk-decode-bytes-of (code)
  "the host bytes per decoded texel for codec guest format CODE when it uses TEXDEC (0 for none)"
  `(case ,code
     ,@(loop for g in (vk-guest-formats :texture)
             for p = (vk-decode-plan g :texture)
             when p collect `(,(tf-code g) ,(texfmt-block-bytes (getf p :host))))
     (otherwise 0)))

(defmacro vk-decode-float-p (code)
  "1 when codec guest format CODE decodes integer channels into a floating-point fallback VkFormat, else 0"
  `(case ,code
     ,@(loop for g in (vk-guest-formats :texture)
             for p = (vk-decode-plan g :texture)
             for dec = (and p (texfmt-decode-texfmt g))
             when (and p dec
                       (not (string= (symbol-name (third (first (texfmt-fields dec)))) "SFLOAT"))
                       (string= (symbol-name (third (first (texfmt-fields (getf p :host))))) "SFLOAT"))
             collect `(,(tf-code g) 1))
     (otherwise 0)))

(defmacro vk-format-transform (code use)
  "how guest bytes become host bytes: 0 copy, 1 repack, n swap every n bytes"
  `(vk-plan-case ,code ,use ,(lambda (g p) (declare (ignore g)) (vk-plan-transform p))))

(defmacro vk-format-host-bytes (code use)
  "the bytes of a host block of guest format CODE's plan for USE"
  `(vk-plan-case ,code ,use ,(lambda (g p) (declare (ignore g)) (texfmt-block-bytes (getf p :host)))))

(defmacro vk-texture-channel (code c)
  "the canonical component swizzle of the host view that reads channel C (0..3 = r g b a) of
   texture format CODE, including fallback-decoded codecs"
  (flet ((swizzle-case (g p)
           (let ((s (mapcar #'vk-swizzle-code (texfmt-swizzle g p))))
             `(case ,c (0 ,(first s)) (1 ,(second s)) (2 ,(third s)) (otherwise ,(fourth s))))))
    `(case ,code
       ,@(loop for g in (vk-guest-formats :texture)
               for p = (or (vk-plan g :texture) (vk-decode-plan g :texture))
               for o = (vk-optional-plan g :texture)
               when (and p o)
                 collect `(,(tf-code g) (if (= (aref *vk-format-on* ,(vk-optional-index o)) 1)
                                            ,(swizzle-case g o)
                                            ,(swizzle-case g p)))
               else when (or p o)
                 collect `(,(tf-code g) ,(swizzle-case g (or p o))))
       (otherwise 0))))

(defmacro vk-repack (code use reader writer)
  "one block of guest format CODE converted for USE into its host format (repack plans only)"
  `(vk-plan-case ,code ,use
                 ,(lambda (g p)
                    (if (eq (getf p :transform) :repack)
                        (texfmt-repack-form g p (lambda (n o) `(,reader ,n ,o))
                                            (lambda (n o v) `(,writer ,n ,o ,v)))
                        nil))
                 nil))

(defmacro vk-format-zero-pad-repack-p (code use)
  "1 when guest format CODE's Vulkan :repack plan for USE is a pure byte-copy + zero-pad (GPU +idxrepack-restride+), else 0"
  `(vk-plan-case ,code ,use
                 ,(lambda (g p) (if (core::texfmt-plan-zero-pad-copy-p g p) 1 0))
                 0))

(defmacro vk-repack-span (code use count src-buf src-stride dst-buf dst-stride)
  "repack COUNT elements of guest format CODE for USE from SRC-BUF to DST-BUF with format dispatch hoisted outside the loop"
  (let ((c (gensym "N")) (sb (gensym "SB")) (ss (gensym "SS"))
        (db (gensym "DB")) (ds (gensym "DS")))
    `(let ((,c ,count) (,sb ,src-buf) (,ss ,src-stride) (,db ,dst-buf) (,ds ,dst-stride))
       (declare (type u32 ,c ,ss ,ds))
       (vk-plan-case ,code ,use
                     ,(lambda (g p)
                        (if (eq (getf p :transform) :repack)
                            (texfmt-repack-span-form g p c sb ss db ds)
                            nil))
                     nil))))

(defmacro vk-unpack (code use reader writer put get)
  "one block of host format converted back to guest format CODE for USE (non-copy plans)"
  `(vk-plan-case ,code ,use
                 ,(lambda (g p)
                    (let* ((h (getf p :host))
                           (lf (and (not (eq (getf p :transform) :copy))
                                    (texfmt-load-form h (lambda (bits o) `(,reader ,bits ,o))
                                                      (lambda (k v) `(,put ,k ,v)))))
                           (sf (and lf (texfmt-store-form g (lambda (k) `(,get ,k))
                                                          (lambda (bits o v) `(,writer ,bits ,o ,v))))))
                      (when sf `(progn ,lf ,sf nil))))
                 nil))

(defmacro vk-srgb-format (vkformat)
  "the sampled _SRGB sibling of VKFORMAT, 0 for none"
  `(case ,vkformat
     ,@(loop for f in *texfmts*
             for name = (and (tf-host f) (tf-name f))
             for s = (and name (search "_UNORM" name))
             for srgb = (and s (concatenate 'string (subseq name 0 s) "_SRGB" (subseq name (+ s 6))))
             for sf = (and srgb (texfmt-find srgb nil))
             when (and sf (member :sampled (getf (tf-props sf) :features)))
               collect `(,(tf-code f) ,(tf-code sf)))
     (otherwise 0)))

(defmacro vk-srgb-format-p (vkformat)
  "is VKFORMAT an _SRGB or _SRGB_BLOCK format?"
  `(case ,vkformat
     (,(loop for f in *texfmts*
             for name = (and (tf-host f) (tf-name f))
             when (and name (search "_SRGB" name))
               collect (tf-code f))
      t)
     (otherwise nil)))

(defmacro vk-compare-format-p (vkformat)
  "does VKFORMAT support depth-compare sampling (:compare) on this Vulkan target?"
  (let ((spec-p (equal (and *vk-format-support* (gethash :model *vk-format-support*)) "spec"))
        (one-of (apply #'append *vk-spec-one-of*)))
    `(case ,vkformat
       (,(loop for f in *texfmts*
               for name = (and (tf-host f) (tf-name f))
               when (and name
                         (or (member :compare (getf (tf-props f) :features))
                             (and spec-p (member name one-of :test #'string=))))
                 collect (tf-code f))
        t)
       (otherwise nil))))

(defmacro vk-depth-format-p (vkformat)
  "is VKFORMAT a depth (or depth/stencil) format?"
  `(case ,vkformat
     (,(mapcar (lambda (n) (vk-find-value n))
               '("VK_FORMAT_D16_UNORM" "VK_FORMAT_X8_D24_UNORM_PACK32" "VK_FORMAT_D32_SFLOAT"
                 "VK_FORMAT_D16_UNORM_S8_UINT" "VK_FORMAT_D24_UNORM_S8_UINT" "VK_FORMAT_D32_SFLOAT_S8_UINT"))
      t)
     (otherwise nil)))

(defmacro vk-color-compat-class (vkformat)
  "Vulkan format compatibility class id (1..N) for uncompressed single-plane color formats, derived from [VKXML], or 0."
  (let ((by-class (make-hash-table :test 'equal))
        (order nil))
    (dolist (f *vk-formats*)
      (let* ((name (car f)) (plist (cdr f))
             (code (vk-find-value name nil))
             (cls (getf plist :class))
             (comps (getf plist :components)))
        (when (and code (/= code 0) cls
                   (not (getf plist :compressed))
                   (not (getf plist :chroma))
                   (= (or (getf plist :texels) 1) 1)
                   (not (find-if (lambda (c)
                                   (or (member (first c) '("D" "S") :test #'string=)
                                       (member :plane (nthcdr 3 c))))
                                 comps)))
          (unless (gethash cls by-class) (push cls order))
          (pushnew code (gethash cls by-class)))))
    `(case ,vkformat
       ,@(loop for cls in (nreverse order)
               for id from 1
               collect `(,(sort (copy-list (gethash cls by-class)) #'<) ,id))
       (otherwise 0))))

(defmacro vk-format-numeric-kind (vkformat)
  "numeric kind of a colour VKFORMAT: 0 float/norm, 1 UINT, 2 SINT"
  `(case ,vkformat
     ,@(flet ((kind-group (tag code)
                (let ((codes (loop for f in *texfmts*
                                   for fs = (and (tf-host f) (not (tf-codec f)) (tf-words f) (texfmt-fields f))
                                   when (and fs
                                             (not (find-if (lambda (fl)
                                                             (member (symbol-name (first fl)) '("D" "S") :test #'string=))
                                                           fs))
                                             (every (lambda (fl)
                                                      (or (string= (symbol-name (first fl)) "X")
                                                          (string= (symbol-name (third fl)) tag)))
                                                    fs))
                                     collect (tf-code f))))
                  (when codes `((,codes ,code))))))
         (nconc (kind-group "UINT" 1) (kind-group "SINT" 2)))
     (otherwise 0)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun vk-format-report (&optional (stream *standard-output*))
    "every guest format's plan per use: host, transform, cost, view swizzle"
    (dolist (use '(:texture :shadow :vertex :color :depth))
      (dolist (g (vk-guest-formats use))
        (let ((p (vk-plan g use)))
          (format stream "~(~A~) ~(~A~) #x~X -> ~A~%" use (tf-name g) (tf-code g)
                  (if p
                      (format nil "~A ~(~S~) cost ~A~@[ swizzle ~(~{~A~^ ~}~)~]"
                              (tf-name (getf p :host)) (getf p :transform) (texfmt-cost p)
                              (and (member use '(:texture :shadow)) (texfmt-swizzle g p)))
                      "none")))))))
