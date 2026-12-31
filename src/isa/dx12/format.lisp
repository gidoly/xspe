;;;; format.lisp - DXGI formats as core texel formats, and guest formats lowered to them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Maps canonical src/core/texfmt.lisp formats to DXGI_FORMAT values from
;;;; gen/formats.lisp ([DXHEADERS], [D3D12SPEC]).
;;;;
;;;; DXGI packed 16-bit and 32-bit formats name components LSB-to-MSB in
;;;; [DXHEADERS] (dxgiformat.h), whereas core texfmt words list fields
;;;; MSB-to-LSB:
;;;;   DXGI_FORMAT_B5G6R5_UNORM    -> (16 (r 5 unorm) (g 6 unorm) (b 5 unorm))
;;;;   DXGI_FORMAT_B5G5R5A1_UNORM  -> (16 (a 1 unorm) (r 5 unorm) (g 5 unorm) (b 5 unorm))
;;;;   DXGI_FORMAT_B4G4R4A4_UNORM  -> (16 (a 4 unorm) (r 4 unorm) (g 4 unorm) (b 4 unorm))
;;;;   DXGI_FORMAT_A4B4G4R4_UNORM  -> (16 (r 4 unorm) (g 4 unorm) (b 4 unorm) (a 4 unorm))
;;;;   DXGI_FORMAT_R10G10B10A2_UNORM -> (32 (a 2 unorm) (b 10 unorm) (g 10 unorm) (r 10 unorm))
;;;;   DXGI_FORMAT_R11G11B10_FLOAT -> (32 (b 10 ufloat) (g 11 ufloat) (r 11 ufloat))
;;;;
;;;; Direct3D 12 natively supports DXGI_FORMAT_D24_UNORM_S8_UINT alongside
;;;; DXGI_FORMAT_D32_FLOAT_S8X24_UINT, DXGI_FORMAT_D32_FLOAT, and
;;;; DXGI_FORMAT_D16_UNORM, as well as BC1-BC7 block-compressed formats.

(in-package :isa.dx12)

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defun dx12-sym (name)
    (intern (string-upcase name) :isa.dx12))

  (defun dx12-intern-tree (tree)
    (cond ((null tree) nil)
          ((symbolp tree) (dx12-sym (symbol-name tree)))
          ((consp tree) (cons (dx12-intern-tree (car tree)) (dx12-intern-tree (cdr tree))))
          (t tree)))

  ;; Ordinary, packed, and depth/stencil DXGI formats ->
  ;;   (name words channels stencil-p features)
  (defparameter *dx12-pixel-format-defs*
    (let ((rt-flt '(:sampled :filter :color :blend :write :msaa :vertex))
          (rt-int '(:sampled :color :write :msaa :vertex))
          (rt-pk  '(:sampled :filter :color :blend :msaa))
          (vtx-3  '(:sampled :vertex))
          (depth  '(:sampled :depth :compare :msaa)))
      (list
        ;; 8-bit
        (list "DXGI_FORMAT_A8_UNORM" '((8 (a 8 unorm))) '(0 0 0 a) nil '(:sampled :filter :color :blend))
        (list "DXGI_FORMAT_R8_UNORM" '((8 (r 8 unorm))) nil nil rt-flt)
        (list "DXGI_FORMAT_R8_SNORM" '((8 (r 8 snorm))) nil nil rt-flt)
        (list "DXGI_FORMAT_R8_UINT" '((8 (r 8 uint))) nil nil rt-int)
        (list "DXGI_FORMAT_R8_SINT" '((8 (r 8 sint))) nil nil rt-int)
        ;; 16-bit ordinary
        (list "DXGI_FORMAT_R16_UNORM" '((16 (r 16 unorm))) nil nil rt-flt)
        (list "DXGI_FORMAT_R16_SNORM" '((16 (r 16 snorm))) nil nil rt-flt)
        (list "DXGI_FORMAT_R16_UINT" '((16 (r 16 uint))) nil nil rt-int)
        (list "DXGI_FORMAT_R16_SINT" '((16 (r 16 sint))) nil nil rt-int)
        (list "DXGI_FORMAT_R16_FLOAT" '((16 (r 16 sfloat))) nil nil rt-flt)
        (list "DXGI_FORMAT_R8G8_UNORM" '((8 (r 8 unorm)) (8 (g 8 unorm))) nil nil rt-flt)
        (list "DXGI_FORMAT_R8G8_SNORM" '((8 (r 8 snorm)) (8 (g 8 snorm))) nil nil rt-flt)
        (list "DXGI_FORMAT_R8G8_UINT" '((8 (r 8 uint)) (8 (g 8 uint))) nil nil rt-int)
        (list "DXGI_FORMAT_R8G8_SINT" '((8 (r 8 sint)) (8 (g 8 sint))) nil nil rt-int)
        ;; 16-bit packed (LSB-to-MSB in DXGI -> MSB-to-LSB in core texfmt)
        (list "DXGI_FORMAT_B5G6R5_UNORM" '((16 (r 5 unorm) (g 6 unorm) (b 5 unorm))) nil nil rt-pk)
        (list "DXGI_FORMAT_B5G5R5A1_UNORM" '((16 (a 1 unorm) (r 5 unorm) (g 5 unorm) (b 5 unorm))) nil nil rt-pk)
        (list "DXGI_FORMAT_B4G4R4A4_UNORM" '((16 (a 4 unorm) (r 4 unorm) (g 4 unorm) (b 4 unorm))) nil nil '(:sampled :filter))
        (list "DXGI_FORMAT_A4B4G4R4_UNORM" '((16 (r 4 unorm) (g 4 unorm) (b 4 unorm) (a 4 unorm))) nil nil '(:sampled :filter))
        ;; 32-bit ordinary
        (list "DXGI_FORMAT_R32_UINT" '((32 (r 32 uint))) nil nil rt-int)
        (list "DXGI_FORMAT_R32_SINT" '((32 (r 32 sint))) nil nil rt-int)
        (list "DXGI_FORMAT_R32_FLOAT" '((32 (r 32 sfloat))) nil nil rt-flt)
        (list "DXGI_FORMAT_R16G16_UNORM" '((16 (r 16 unorm)) (16 (g 16 unorm))) nil nil rt-flt)
        (list "DXGI_FORMAT_R16G16_SNORM" '((16 (r 16 snorm)) (16 (g 16 snorm))) nil nil rt-flt)
        (list "DXGI_FORMAT_R16G16_UINT" '((16 (r 16 uint)) (16 (g 16 uint))) nil nil rt-int)
        (list "DXGI_FORMAT_R16G16_SINT" '((16 (r 16 sint)) (16 (g 16 sint))) nil nil rt-int)
        (list "DXGI_FORMAT_R16G16_FLOAT" '((16 (r 16 sfloat)) (16 (g 16 sfloat))) nil nil rt-flt)
        (list "DXGI_FORMAT_R8G8B8A8_UNORM" '((8 (r 8 unorm)) (8 (g 8 unorm)) (8 (b 8 unorm)) (8 (a 8 unorm))) nil nil rt-flt)
        (list "DXGI_FORMAT_R8G8B8A8_UNORM_SRGB" '((8 (r 8 srgb)) (8 (g 8 srgb)) (8 (b 8 srgb)) (8 (a 8 unorm))) nil nil '(:sampled :filter :color :blend :msaa))
        (list "DXGI_FORMAT_R8G8B8A8_SNORM" '((8 (r 8 snorm)) (8 (g 8 snorm)) (8 (b 8 snorm)) (8 (a 8 snorm))) nil nil rt-flt)
        (list "DXGI_FORMAT_R8G8B8A8_UINT" '((8 (r 8 uint)) (8 (g 8 uint)) (8 (b 8 uint)) (8 (a 8 uint))) nil nil rt-int)
        (list "DXGI_FORMAT_R8G8B8A8_SINT" '((8 (r 8 sint)) (8 (g 8 sint)) (8 (b 8 sint)) (8 (a 8 sint))) nil nil rt-int)
        (list "DXGI_FORMAT_B8G8R8A8_UNORM" '((8 (b 8 unorm)) (8 (g 8 unorm)) (8 (r 8 unorm)) (8 (a 8 unorm))) nil nil rt-flt)
        (list "DXGI_FORMAT_B8G8R8A8_UNORM_SRGB" '((8 (b 8 srgb)) (8 (g 8 srgb)) (8 (r 8 srgb)) (8 (a 8 unorm))) nil nil '(:sampled :filter :color :blend :msaa))
        (list "DXGI_FORMAT_B8G8R8X8_UNORM" '((8 (b 8 unorm)) (8 (g 8 unorm)) (8 (r 8 unorm)) (8 (x 8 unorm))) '(r g b 1) nil '(:sampled :filter :color :blend :msaa))
        (list "DXGI_FORMAT_B8G8R8X8_UNORM_SRGB" '((8 (b 8 srgb)) (8 (g 8 srgb)) (8 (r 8 srgb)) (8 (x 8 unorm))) '(r g b 1) nil '(:sampled :filter :color :blend :msaa))
        ;; 32-bit packed
        (list "DXGI_FORMAT_R10G10B10A2_UNORM" '((32 (a 2 unorm) (b 10 unorm) (g 10 unorm) (r 10 unorm))) nil nil rt-flt)
        (list "DXGI_FORMAT_R10G10B10A2_UINT" '((32 (a 2 uint) (b 10 uint) (g 10 uint) (r 10 uint))) nil nil rt-int)
        (list "DXGI_FORMAT_R11G11B10_FLOAT" '((32 (b 10 ufloat) (g 11 ufloat) (r 11 ufloat))) nil nil '(:sampled :filter :color :blend :write :msaa))
        ;; 64-bit ordinary
        (list "DXGI_FORMAT_R32G32_UINT" '((32 (r 32 uint)) (32 (g 32 uint))) nil nil rt-int)
        (list "DXGI_FORMAT_R32G32_SINT" '((32 (r 32 sint)) (32 (g 32 sint))) nil nil rt-int)
        (list "DXGI_FORMAT_R32G32_FLOAT" '((32 (r 32 sfloat)) (32 (g 32 sfloat))) nil nil rt-flt)
        (list "DXGI_FORMAT_R16G16B16A16_UNORM" '((16 (r 16 unorm)) (16 (g 16 unorm)) (16 (b 16 unorm)) (16 (a 16 unorm))) nil nil rt-flt)
        (list "DXGI_FORMAT_R16G16B16A16_SNORM" '((16 (r 16 snorm)) (16 (g 16 snorm)) (16 (b 16 snorm)) (16 (a 16 snorm))) nil nil rt-flt)
        (list "DXGI_FORMAT_R16G16B16A16_UINT" '((16 (r 16 uint)) (16 (g 16 uint)) (16 (b 16 uint)) (16 (a 16 uint))) nil nil rt-int)
        (list "DXGI_FORMAT_R16G16B16A16_SINT" '((16 (r 16 sint)) (16 (g 16 sint)) (16 (b 16 sint)) (16 (a 16 sint))) nil nil rt-int)
        (list "DXGI_FORMAT_R16G16B16A16_FLOAT" '((16 (r 16 sfloat)) (16 (g 16 sfloat)) (16 (b 16 sfloat)) (16 (a 16 sfloat))) nil nil rt-flt)
        ;; 96-bit (vertex / SRV buffer)
        (list "DXGI_FORMAT_R32G32B32_FLOAT" '((32 (r 32 sfloat)) (32 (g 32 sfloat)) (32 (b 32 sfloat))) nil nil vtx-3)
        (list "DXGI_FORMAT_R32G32B32_UINT" '((32 (r 32 uint)) (32 (g 32 uint)) (32 (b 32 uint))) nil nil vtx-3)
        (list "DXGI_FORMAT_R32G32B32_SINT" '((32 (r 32 sint)) (32 (g 32 sint)) (32 (b 32 sint))) nil nil vtx-3)
        ;; 128-bit ordinary
        (list "DXGI_FORMAT_R32G32B32A32_UINT" '((32 (r 32 uint)) (32 (g 32 uint)) (32 (b 32 uint)) (32 (a 32 uint))) nil nil rt-int)
        (list "DXGI_FORMAT_R32G32B32A32_SINT" '((32 (r 32 sint)) (32 (g 32 sint)) (32 (b 32 sint)) (32 (a 32 sint))) nil nil rt-int)
        (list "DXGI_FORMAT_R32G32B32A32_FLOAT" '((32 (r 32 sfloat)) (32 (g 32 sfloat)) (32 (b 32 sfloat)) (32 (a 32 sfloat))) nil nil rt-flt)
        ;; Depth / stencil
        (list "DXGI_FORMAT_D16_UNORM" '((16 (d 16 unorm))) '(d 0 0 1) nil depth)
        (list "DXGI_FORMAT_D32_FLOAT" '((32 (d 32 sfloat))) '(d 0 0 1) nil depth)
        (list "DXGI_FORMAT_D24_UNORM_S8_UINT" '((32 (x 8 unorm) (d 24 unorm))) '(d 0 0 1) t depth)
        (list "DXGI_FORMAT_D32_FLOAT_S8X24_UINT" '((32 (d 32 sfloat)) (32 (x 32 uint))) '(d 0 0 1) t depth))))

  ;; Block-compressed DXGI formats -> (name codec block channels)
  (defparameter *dx12-compressed-format-defs*
    '(("DXGI_FORMAT_BC1_UNORM" "BC1_RGBA" (4 4 8) (r g b a))
      ("DXGI_FORMAT_BC1_UNORM_SRGB" "BC1_RGBA" (4 4 8) (r g b a))
      ("DXGI_FORMAT_BC2_UNORM" "BC2" (4 4 16) (r g b a))
      ("DXGI_FORMAT_BC2_UNORM_SRGB" "BC2" (4 4 16) (r g b a))
      ("DXGI_FORMAT_BC3_UNORM" "BC3" (4 4 16) (r g b a))
      ("DXGI_FORMAT_BC3_UNORM_SRGB" "BC3" (4 4 16) (r g b a))
      ("DXGI_FORMAT_BC4_UNORM" "BC4" (4 4 8) (r 0 0 1))
      ("DXGI_FORMAT_BC4_SNORM" "BC4_SNORM" (4 4 8) (r 0 0 1))
      ("DXGI_FORMAT_BC5_UNORM" "BC5" (4 4 16) (r g 0 1))
      ("DXGI_FORMAT_BC5_SNORM" "BC5_SNORM" (4 4 16) (r g 0 1))
      ("DXGI_FORMAT_BC6H_UF16" "BC6H_UF16" (4 4 16) (r g b 1))
      ("DXGI_FORMAT_BC6H_SF16" "BC6H_SF16" (4 4 16) (r g b 1))
      ("DXGI_FORMAT_BC7_UNORM" "BC7" (4 4 16) (r g b a))
      ("DXGI_FORMAT_BC7_UNORM_SRGB" "BC7" (4 4 16) (r g b a))))

  (defun dx12-register-formats ()
    "register DXGI formats from gen/formats.lisp as core host texel formats"
    (dolist (f *dx12-formats*)
      (let* ((name (car f))
             (code (dx12-find-value name nil))
             (comp (assoc name *dx12-compressed-format-defs* :test #'string=))
             (plain (assoc name *dx12-pixel-format-defs* :test #'string=)))
        (when code
          (cond (comp
                 (texfmt-register :name name :code code :host t
                                  :codec (second comp) :block (third comp)
                                  :channels (dx12-intern-tree (fourth comp))
                                  :props (list :features '(:sampled :filter))))
                (plain
                 (texfmt-register :name name :code code :host t
                                  :words (dx12-intern-tree (second plain))
                                  :channels (and (third plain) (dx12-intern-tree (third plain)))
                                  :props (list :features (fifth plain)
                                               :stencil (fourth plain)))))))))

  (dx12-register-formats)

  (defun dx12-host-formats (feature)
    (remove-if-not (lambda (f)
                     (let ((nm (string (tf-name f))))
                       (and (tf-host f)
                            (>= (length nm) 12)
                            (string= nm "DXGI_FORMAT_" :end1 12)
                            (member feature (getf (tf-props f) :features)))))
                   (reverse *texfmts*)))

  (defparameter *dx12-use-features*
    '((:texture . :sampled) (:shadow . :compare) (:vertex . :vertex) (:color . :color) (:depth . :depth)))

  (defvar *dx12-plans* (make-hash-table :test 'equal) "(code . use) -> plan or :none")

  (defun dx12-plan (guest use)
    "the cheapest DXGI host plan of GUEST (a texfmt) for USE, or nil"
    (let* ((key (cons (tf-code guest) use))
           (p (gethash key *dx12-plans*)))
      (if p
          (and (not (eq p :none)) p)
          (let* ((hosts (dx12-host-formats (cdr (assoc use *dx12-use-features*))))
                 (swizzle (member use '(:texture :shadow :depth)))
                 (best nil) (best-cost 0))
            (dolist (h hosts)
              (let ((plan (texfmt-plan guest h :swizzle swizzle)))
                (when plan
                  (let ((c (+ (texfmt-cost plan)
                              (if (and (eq use :texture)
                                       (not (member :filter (getf (tf-props h) :features))))
                                  128 0)
                              (if (and (eq use :depth)
                                       (texfmt-field guest 's)
                                       (not (getf (tf-props h) :stencil)))
                                  256 0))))
                    (when (or (null best) (< c best-cost))
                      (setq best plan best-cost c))))))
            ;; DXGI has no standalone S8_UINT depth/stencil format; back stencil-only
            ;; guest depth targets with D24_UNORM_S8_UINT.
            (when (and (null best) (eq use :depth)
                       (texfmt-field guest 's) (not (texfmt-field guest 'd)))
              (let ((d24s8 (find "DXGI_FORMAT_D24_UNORM_S8_UINT" hosts :key #'tf-name :test #'string=)))
                (when d24s8
                  (setq best (list :host d24s8 :transform :repack :assignment nil :inexact 0 :cost 64)))))
            (setf (gethash key *dx12-plans*) (or best :none))
            best))))

  (defun dx12-decode-plan (guest use)
    "when GUEST is a codec format with no native DXGI plan, the cheapest DXGI plan for its decoded texels, or nil"
    (let ((dec (and (null (dx12-plan guest use)) (texfmt-decode-texfmt guest))))
      (when dec
        (let ((hosts (remove-if (lambda (h)
                                  (and (not (texfmt-field dec 'd))
                                       (find "D" (texfmt-fields h) :key (lambda (fl) (symbol-name (first fl)))
                                                                   :test #'string=)))
                                (dx12-host-formats (cdr (assoc use *dx12-use-features*)))))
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

  (defun dx12-guest-formats (use)
    "the guest formats that declare USE"
    (remove-if-not (lambda (f) (and (not (tf-host f)) (member use (tf-usage f))))
                   (reverse *texfmts*)))

  (defun dx12-plan-transform (plan)
    (let ((tr (getf plan :transform)))
      (cond ((eq tr :copy) 0) ((eq tr :repack) 1) (t (second tr)))))

  (defun dx12-swizzle-code (s)
    (gfx-enum-code 'component-swizzle (intern (symbol-name s) :core))))

;;; ---- format primitives -----------------------------------------------------------------------------

(define-texfmt-texel)

;;; ---- run-time format macros ------------------------------------------------------------------------

(defmacro dx12-plan-case (code use fn &optional (otherwise 0))
  "a CASE over the guest codes of USE: (funcall FN guest plan) for each that has a DXGI host plan"
  `(case ,code
     ,@(loop for g in (dx12-guest-formats use)
             for p = (dx12-plan g use)
             when p collect `(,(tf-code g) ,(funcall fn g p)))
     (otherwise ,otherwise)))

(defmacro dx12-format-of (code use)
  "the DXGI_FORMAT that guest format CODE becomes for USE, 0 when none"
  `(dx12-plan-case ,code ,use ,(lambda (g p) (declare (ignore g)) (tf-code (getf p :host)))))

(defmacro dx12-decode-plan-case (code use fn &optional (otherwise 0))
  "a CASE over guest codec formats lacking a native DXGI plan that have a decoded fallback plan"
  `(case ,code
     ,@(loop for g in (dx12-guest-formats use)
             for p = (dx12-decode-plan g use)
             when p collect `(,(tf-code g) ,(funcall fn g p)))
     (otherwise ,otherwise)))

(defmacro dx12-decode-format-of (code use)
  "the decoded fallback DXGI_FORMAT for codec guest format CODE lacking a native DXGI plan, 0 when none"
  `(dx12-decode-plan-case ,code ,use ,(lambda (g p) (declare (ignore g)) (tf-code (getf p :host)))))

(defmacro dx12-decode-host-bytes (code use)
  "the decoded texel bytes for codec guest format CODE lacking a native DXGI plan, 0 when none"
  `(dx12-decode-plan-case ,code ,use ,(lambda (g p) (declare (ignore g)) (texfmt-block-bytes (getf p :host)))))

(defmacro dx12-decode-channel (code c)
  "the canonical component swizzle of a decoded fallback DX12 SRV reading channel C (0..3 = r g b a)"
  `(dx12-decode-plan-case ,code :texture
                          ,(lambda (g p)
                             (let ((s (mapcar #'dx12-swizzle-code (texfmt-swizzle (texfmt-decode-texfmt g) p))))
                               `(case ,c (0 ,(first s)) (1 ,(second s)) (2 ,(third s)) (otherwise ,(fourth s)))))))

;; [WINE1123] libs/vkd3d/libs/vkd3d/device.c, d3d12_device_CheckFeatureSupport, D3D12_FEATURE_FORMAT_SUPPORT: the
;; D3D12_FORMAT_SUPPORT1 and SUPPORT2 bits (include/d3d12.idl) of a DXGI format from its features in the table above, as
;; vkd3d derives them from the Vulkan format features: an image format the four texture dimensions (10h-80h); :sampled
;; SHADER_LOAD, MULTISAMPLE_LOAD and SHADER_GATHER, with :depth also the two comparisons; :filter SHADER_SAMPLE and MIP;
;; :color RENDER_TARGET and MULTISAMPLE_RENDERTARGET, and MULTISAMPLE_RESOLVE (vkd3d's blit source; *xspe's choice*: a
;; colour format is one); :blend BLENDABLE; :depth DEPTH_STENCIL; :write TYPED_UNORDERED_ACCESS_VIEW and SUPPORT2
;; UAV_TYPED_STORE; R16_UINT and R32_UINT IA_INDEX_BUFFER; :vertex BUFFER and IA_VERTEX_BUFFER; R32_UINT and R32_SINT
;; the six UAV atomics (3Fh: Vulkan requires the storage image atomics of R32 integers, [VKSPEC] *(unverified: the
;; section)*). A format that is no texel format here (typeless, video) is not in the case: OTHERWISE.
(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun dx12-format-support-bits (f)
    "(support1 . support2) of the DXGI host format F"
    (let* ((ft (getf (tf-props f) :features)) (nm (string (tf-name f))) (s1 0) (s2 0))
      (flet ((on (bits feature) (when (member feature ft) (setq s1 (logior s1 bits)))))
        (when ft (setq s1 (logior s1 #xF0)))
        (on #xC00100 :sampled)
        (when (and (member :sampled ft) (member :depth ft)) (setq s1 (logior s1 #x4000400)))
        (on #x1200 :filter)
        (on #x244000 :color)
        (on #x8000 :blend)
        (on #x10000 :depth)
        (on #x2000000 :write)
        (on #x3 :vertex)
        (when (member :write ft) (setq s2 (logior s2 #x80)))
        (when (member nm '("DXGI_FORMAT_R16_UINT" "DXGI_FORMAT_R32_UINT") :test #'string=) (setq s1 (logior s1 4)))
        (when (member nm '("DXGI_FORMAT_R32_UINT" "DXGI_FORMAT_R32_SINT") :test #'string=) (setq s2 (logior s2 #x3F))))
      (cons s1 s2))))

(defmacro dx12-format-support (code which &optional (otherwise #xFFFFFFFF))
  "D3D12_FORMAT_SUPPORT1 (WHICH 1) or SUPPORT2 (WHICH 2) of DXGI format CODE, OTHERWISE for a format not described"
  `(case ,code
     ,@(loop for f in (reverse *texfmts*)
             for nm = (string (tf-name f))
             when (and (tf-host f) (>= (length nm) 12) (string= nm "DXGI_FORMAT_" :end1 12))
               collect (let ((b (dx12-format-support-bits f))) `(,(tf-code f) ,(if (= which 1) (car b) (cdr b)))))
     (otherwise ,otherwise)))

(defmacro dx12-format-transform (code use)
  "how guest bytes become host bytes: 0 copy, 1 repack, n swap every n bytes"
  `(dx12-plan-case ,code ,use ,(lambda (g p) (declare (ignore g)) (dx12-plan-transform p))))

(defmacro dx12-format-host-bytes (code use)
  "the bytes of a host block of guest format CODE's plan for USE"
  `(dx12-plan-case ,code ,use ,(lambda (g p) (declare (ignore g)) (texfmt-block-bytes (getf p :host)))))

(defmacro dx12-format-guest-bytes (code use)
  "the bytes of a guest block of guest format CODE's plan for USE"
  `(dx12-plan-case ,code ,use ,(lambda (g p) (declare (ignore p)) (texfmt-block-bytes g))))

(defmacro dx12-texture-channel (code c)
  "the canonical component swizzle of the DX12 shader resource view reading channel C (0..3 = r g b a)"
  `(dx12-plan-case ,code :texture
                   ,(lambda (g p)
                      (let ((s (mapcar #'dx12-swizzle-code (texfmt-swizzle g p))))
                        `(case ,c (0 ,(first s)) (1 ,(second s)) (2 ,(third s)) (otherwise ,(fourth s)))))))

(defmacro dx12-repack (code use reader writer)
  "one block of guest format CODE converted for USE into its DXGI host format (repack plans only)"
  `(dx12-plan-case ,code ,use
                   ,(lambda (g p)
                      (if (eq (getf p :transform) :repack)
                          (texfmt-repack-form g p (lambda (n o) `(,reader ,n ,o))
                                              (lambda (n o v) `(,writer ,n ,o ,v)))
                          nil))
                   nil))

(defmacro dx12-format-zero-pad-repack-p (code use)
  "1 when guest format CODE's DX12 :repack plan for USE is a pure byte-copy + zero-pad (GPU +idxrepack-restride+), else 0"
  `(dx12-plan-case ,code ,use
                   ,(lambda (g p) (if (core::texfmt-plan-zero-pad-copy-p g p) 1 0))
                   0))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun dx12-plan-gpu-vrepack-kind (guest plan)
    "Return GPU +idxrepack-vrepack+ submode (1..5) for a non-zero-pad :repack PLAN, or 0.
     1=u8->f32, 2=s8->f32, 3=u16->f32, 4=s16->f32 (USCALED/SSCALED, 1..4 comps),
     5=R10G10B10A2_SNORM->R32G32B32A32_FLOAT."
    (when (and plan (eq (getf plan :transform) :repack))
      (let* ((host (getf plan :host))
             (a (getf plan :assignment))
             (gbytes (and host (texfmt-block-bytes guest)))
             (hbytes (and host (texfmt-block-bytes host))))
        (when (and host
                   (eq (getf (tf-props guest) :endian :big) :little)
                   (eq (getf (tf-props host) :endian :little) :little)
                   (> gbytes 0) (>= hbytes 4) (= (logand hbytes 3) 0))
          (let ((gfields nil) (hfields nil))
            (dolist (gw (core::texfmt-word-offsets guest))
              (let ((hi (second gw)))
                (dolist (fl (third gw))
                  (setq hi (- hi (second fl)))
                  (push (list (symbol-name (first fl)) (second fl) (core::texfmt-kind-name (third fl))
                              (+ (* 8 (first gw)) hi))
                        gfields))))
            (dolist (hw (core::texfmt-word-offsets host))
              (let ((hi (second hw)))
                (dolist (fl (third hw))
                  (setq hi (- hi (second fl)))
                  (push (list (symbol-name (first fl)) (second fl) (core::texfmt-kind-name (third fl))
                              (+ (* 8 (first hw)) hi))
                        hfields))))
            (setq gfields (nreverse gfields)
                  hfields (nreverse hfields))
            ;; Submodes 1..4: sequential 8/16-bit USCALED/SSCALED -> 32-bit SFLOAT words
            (when (and (= (length hfields) (length gfields))
                       (<= 1 (length hfields) 4)
                       (every (lambda (hf) (and (= (second hf) 32) (string= (third hf) "SFLOAT"))) hfields))
              (let* ((first-g (first gfields))
                     (gbits (second first-g))
                     (gkind (third first-g))
                     (ok (and (or (= gbits 8) (= gbits 16))
                              (or (string= gkind "USCALED") (string= gkind "SSCALED")))))
                (when ok
                  (let ((idx 0))
                    (dolist (hf hfields)
                      (let* ((p (rassoc (first hf) a :key #'symbol-name :test #'string=))
                             (gf (and p (assoc (symbol-name (car p)) gfields :test #'string=))))
                        (unless (and gf
                                     (= (second gf) gbits)
                                     (string= (third gf) gkind)
                                     (= (fourth gf) (* idx gbits))
                                     (= (fourth hf) (* idx 32)))
                          (setq ok nil)))
                      (setq idx (+ idx 1)))
                    (when ok
                      (return-from dx12-plan-gpu-vrepack-kind
                        (cond ((and (= gbits 8) (string= gkind "USCALED")) 1)
                              ((and (= gbits 8) (string= gkind "SSCALED")) 2)
                              ((and (= gbits 16) (string= gkind "USCALED")) 3)
                              (t 4))))))))
            ;; Submode 5: R10G10B10A2_SNORM (4 bytes) -> RGBA32_FLOAT (16B)
            (when (and (= gbytes 4) (= hbytes 16) (= (length gfields) 4) (= (length hfields) 4))
              (let ((gr (assoc "R" gfields :test #'string=))
                    (gg (assoc "G" gfields :test #'string=))
                    (gb (assoc "B" gfields :test #'string=))
                    (ga (assoc "A" gfields :test #'string=)))
                (when (and gr gg gb ga
                           (= (second gr) 10) (string= (third gr) "SNORM") (= (fourth gr) 0)
                           (= (second gg) 10) (string= (third gg) "SNORM") (= (fourth gg) 10)
                           (= (second gb) 10) (string= (third gb) "SNORM") (= (fourth gb) 20)
                           (= (second ga) 2)  (string= (third ga) "SNORM") (= (fourth ga) 30))
                  (let ((hr (assoc "R" hfields :test #'string=))
                        (hg (assoc "G" hfields :test #'string=))
                        (hb (assoc "B" hfields :test #'string=))
                        (ha (assoc "A" hfields :test #'string=)))
                    (when (and hr hg hb ha
                               (equal (mapcar (lambda (h)
                                                (let ((p (rassoc (first h) a :key #'symbol-name :test #'string=)))
                                                  (and p (symbol-name (car p)))))
                                              (list hr hg hb ha))
                                      '("R" "G" "B" "A"))
                               (= (second hr) 32) (string= (third hr) "SFLOAT") (= (fourth hr) 0)
                               (= (second hg) 32) (string= (third hg) "SFLOAT") (= (fourth hg) 32)
                               (= (second hb) 32) (string= (third hb) "SFLOAT") (= (fourth hb) 64)
                               (= (second ha) 32) (string= (third ha) "SFLOAT") (= (fourth ha) 96))
                      (return-from dx12-plan-gpu-vrepack-kind 5))))))))))
    0))

(defmacro dx12-format-gpu-vrepack-kind (code use)
  "GPU +idxrepack-vrepack+ submode (1..5) for guest format CODE's DX12 :repack plan for USE, else 0"
  `(dx12-plan-case ,code ,use
                   ,(lambda (g p) (dx12-plan-gpu-vrepack-kind g p))
                   0))

(defmacro dx12-repack-span (code use count src-buf src-stride dst-buf dst-stride)
  "repack COUNT elements of guest format CODE for USE from SRC-BUF to DST-BUF with format dispatch hoisted outside the loop"
  (let ((c (gensym "N")) (sb (gensym "SB")) (ss (gensym "SS"))
        (db (gensym "DB")) (ds (gensym "DS")))
    `(let ((,c ,count) (,sb ,src-buf) (,ss ,src-stride) (,db ,dst-buf) (,ds ,dst-stride))
       (declare (type u32 ,c ,ss ,ds))
       (dx12-plan-case ,code ,use
                       ,(lambda (g p)
                          (if (eq (getf p :transform) :repack)
                              (texfmt-repack-span-form g p c sb ss db ds)
                              nil))
                       nil))))

(defmacro dx12-srgb-format (dxgiformat)
  "the sampled _SRGB sibling of DXGIFORMAT, 0 for none"
  `(case ,dxgiformat
     ,@(loop for f in *texfmts*
             for name = (and (tf-host f) (tf-name f))
             for srgb = (and name (concatenate 'string name "_SRGB"))
             for sf = (and srgb (texfmt-find srgb nil))
             when (and sf (member :sampled (getf (tf-props sf) :features)))
               collect `(,(tf-code f) ,(tf-code sf)))
     (otherwise 0)))

(defmacro dx12-srgb-format-p (dxgiformat)
  "is DXGIFORMAT an _SRGB format?"
  `(case ,dxgiformat
     (,(loop for f in *texfmts*
             for name = (and (tf-host f) (tf-name f))
             when (and name (>= (length name) 5)
                       (string= name "_SRGB" :start1 (- (length name) 5)))
               collect (tf-code f))
      t)
     (otherwise nil)))

(defmacro dx12-depth-format-p (dxgiformat)
  "is DXGIFORMAT a depth or depth/stencil format?"
  `(case ,dxgiformat
     (,(mapcar #'dx12-find-value
               '("DXGI_FORMAT_D16_UNORM" "DXGI_FORMAT_D32_FLOAT"
                 "DXGI_FORMAT_D24_UNORM_S8_UINT" "DXGI_FORMAT_D32_FLOAT_S8X24_UINT"))
      t)
     (otherwise nil)))

(defmacro dx12-vertex-format-align (dxgiformat)
  "D3D12 Input Assembler byte alignment (1, 2, or 4) for DXGI vertex format DXGIFORMAT, or 0 if not a valid IA vertex format."
  `(case ,dxgiformat
     ,@(loop for f in (reverse *texfmts*)
             for nm = (string (tf-name f))
             when (and (tf-host f)
                       (>= (length nm) 12) (string= nm "DXGI_FORMAT_" :end1 12)
                       (member :vertex (getf (tf-props f) :features)))
               collect `(,(tf-code f) ,(min 4 (max 1 (texfmt-block-bytes f)))))
     (otherwise 0)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun dx12-format-report (&optional (stream *standard-output*))
    "every guest format's DXGI plan per use: host, transform, cost, view swizzle"
    (dolist (use '(:texture :shadow :vertex :color :depth))
      (dolist (g (dx12-guest-formats use))
        (let ((p (dx12-plan g use)))
          (format stream "~(~A~) ~(~A~) #x~X -> ~A~%" use (tf-name g) (tf-code g)
                  (if p
                      (format nil "~A ~(~S~) cost ~A~@[ swizzle ~(~{~A~^ ~}~)~]"
                              (tf-name (getf p :host)) (getf p :transform) (texfmt-cost p)
                              (and (member use '(:texture :shadow)) (texfmt-swizzle g p)))
                      "none")))))))
