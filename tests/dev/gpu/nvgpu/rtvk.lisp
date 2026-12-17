;;;; rtvk.lisp - the colour and depth target formats as texel formats, against ScarletNX's Vulkan formats.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each colour and depth format of gen/formats.lisp that fmtgfx.lisp describes (from the header's names): its
;;;; channels and words, the Vulkan format the plan takes under the specification's limits (src/isa/vk/format.lisp,
;;;; the use :color or :depth), and the transform from its words to the format that ScarletNX's renderer takes for
;;;; the same code ([SCARLETNX] src/nx/gpu/vk/format.c: rt_format, vk_zt_format). "copy" there says that the
;;;; description and ScarletNX's format hold the same bytes; another transform or "none" says how they differ. The
;;;; codes with no description follow. Then S8, which has no depth, on the stencil aspect of a depth/stencil format: the
;;;; format of each pick of the spec's "one of", and of a device build's plan. Then each vertex format (SET_VERTEX_ATTRIBUTE_A's key: widths, type << 6,
;;;; swap << 9) with its words and the Vulkan format of the use :vertex.

(in-package :dev.gpu.nvgpu)

;; ScarletNX's formats: (code VkFormat) of rt_format and vk_zt_format (its D24S8 choice where the device has it)
(defparameter *snx-rt*
  '((#xC0 "R32G32B32A32_SFLOAT") (#xC3 "R32G32B32A32_SFLOAT") (#xC1 "R32G32B32A32_SINT")
    (#xC4 "R32G32B32A32_SINT") (#xC2 "R32G32B32A32_UINT") (#xC5 "R32G32B32A32_UINT") (#xC6 "R16G16B16A16_UNORM")
    (#xC7 "R16G16B16A16_SNORM") (#xC8 "R16G16B16A16_SINT") (#xC9 "R16G16B16A16_UINT") (#xCA "R16G16B16A16_SFLOAT")
    (#xCE "R16G16B16A16_SFLOAT") (#xCB "R32G32_SFLOAT") (#xCC "R32G32_SINT") (#xCD "R32G32_UINT")
    (#xCF "B8G8R8A8_UNORM") (#xE6 "B8G8R8A8_UNORM") (#xD0 "B8G8R8A8_SRGB") (#xE7 "B8G8R8A8_SRGB")
    (#xD1 "A2B10G10R10_UNORM_PACK32") (#xD2 "A2B10G10R10_UINT_PACK32") (#xD5 "R8G8B8A8_UNORM")
    (#xF9 "R8G8B8A8_UNORM") (#xD6 "R8G8B8A8_SRGB") (#xFA "R8G8B8A8_SRGB") (#xD7 "R8G8B8A8_SNORM")
    (#xD8 "R8G8B8A8_SINT") (#xD9 "R8G8B8A8_UINT") (#xDA "R16G16_UNORM") (#xDB "R16G16_SNORM") (#xDC "R16G16_SINT")
    (#xDD "R16G16_UINT") (#xDE "R16G16_SFLOAT") (#xDF "A2R10G10B10_UNORM_PACK32") (#xE0 "B10G11R11_UFLOAT_PACK32")
    (#xE3 "R32_SINT") (#xE4 "R32_UINT") (#xE5 "R32_SFLOAT") (#xE8 "R5G6B5_UNORM_PACK16")
    (#xE9 "A1R5G5B5_UNORM_PACK16") (#xF8 "A1R5G5B5_UNORM_PACK16") (#xEA "R8G8_UNORM") (#xEB "R8G8_SNORM")
    (#xEC "R8G8_SINT") (#xED "R8G8_UINT") (#xEE "R16_UNORM") (#xEF "R16_SNORM") (#xF0 "R16_SINT") (#xF1 "R16_UINT")
    (#xF2 "R16_SFLOAT") (#xF3 "R8_UNORM") (#xF4 "R8_SNORM") (#xF5 "R8_SINT") (#xF6 "R8_UINT")))
(defparameter *snx-zt*
  '((#x0A "D32_SFLOAT") (#x13 "D16_UNORM") (#x14 "D24_UNORM_S8_UINT") (#x15 "D24_UNORM_S8_UINT")
    (#x16 "D24_UNORM_S8_UINT") (#x17 "D24_UNORM_S8_UINT") (#x18 "D24_UNORM_S8_UINT") (#x19 "D32_SFLOAT_S8_UINT")))

(defvar *copies* 0)
(defvar *others* 0)

(defun transform-name (p)
  (if p (let ((tr (getf p :transform))) (if (consp tr) (format nil "swap ~D" (second tr)) (string-downcase (symbol-name tr))))
      "none"))

(defun texfmt-of (kind gcode)
  (let ((e (find-if (lambda (e) (and (eq (second e) kind) (= (third e) gcode))) *mx-gfx-texfmts*)))
    (and e (texfmt-find (first e)))))

(defun show-format (kind use gkind f snx)
  (let ((g (texfmt-of gkind (second f))))
    (when g
      (let* ((plan (isa.vk::vk-plan g use))
             (alts (and (null plan) (eq use :depth) (isa.vk::vk-depth-alternatives g)))
             (theirs (cadr (assoc (second f) snx)))
             (host (and theirs (texfmt-find (concatenate 'string "VK_FORMAT_" theirs) nil)))
             (tp (and host (if (eq use :depth) (isa.vk::vk-depth-plan g host) (texfmt-plan g host :swizzle nil)))))
        (format t "~A ~2,'0X ~(~A~): ~S ~S -> ~A ~A; ScarletNX ~A~@[ ~A~]~%" kind (second f) (first f) (tf-channels g)
                (tf-words g)
                (cond (plan (tf-name (getf plan :host)))
                      (alts (format nil "one of~{ ~A~}" (mapcar (lambda (a) (tf-name (getf (second a) :host))) (cdr alts))))
                      (t "none"))
                (if alts (transform-name (second (second alts))) (transform-name plan))
                (or theirs "-") (and theirs (transform-name tp)))
        (when theirs
          (if (and tp (eq (getf tp :transform) :copy)) (incf *copies*) (incf *others*)))))))

(dolist (f (mx-formats-of :color)) (show-format "color" :color :color f *snx-rt*))
(dolist (f (mx-formats-of :zeta)) (show-format "zeta" :depth :zeta f *snx-zt*))
(format t "not described:~{ ~(~A~)~}~%"
        (append (loop for f in (mx-formats-of :color) unless (texfmt-of :color (second f)) collect (first f))
                (loop for f in (mx-formats-of :zeta) unless (texfmt-of :zeta (second f)) collect (first f))))
(format t "ScarletNX's codes: ~D the same bytes, ~D not~%" *copies* *others*)
;; S8 (a stencil and no depth) on the stencil aspect of the spec's "one of" (D24S8, D32S8): the format of each pick
;; at the presenter's open; and in a device build, the plan over the device's depth formats (given in the other
;; order): D24S8 when it has it, else D32S8, as ScarletNX's vk_zt_format takes them; none on D16 (no stencil)
(let ((s8 (texfmt-of :zeta #x17)) (z24s8 (texfmt-of :zeta #x14))
      (d24s8 (texfmt-find "VK_FORMAT_D24_UNORM_S8_UINT")) (d32s8 (texfmt-find "VK_FORMAT_D32_SFLOAT_S8_UINT"))
      (s8u (texfmt-find "VK_FORMAT_S8_UINT" nil)))
  (dolist (pick '(0 1 #xFF))
    (setf (aref isa.vk:*vk-depth-pick* 0) pick)
    (format t "zeta 17 s8 with the pick ~D: VkFormat ~D; zeta 14 z24s8: ~D~%" pick
            (isa.vk:vk-format-of (tf-code s8) :depth) (isa.vk:vk-format-of (tf-code z24s8) :depth)))
  (setf (aref isa.vk:*vk-depth-pick* 0) #xFF)
  (dolist (hosts (list (list d32s8 d24s8) (list d32s8) (list (texfmt-find "VK_FORMAT_D16_UNORM"))))
    (let ((p (isa.vk::vk-plan-over s8 :depth hosts)))
      (format t "~(~A~) over~{ ~A~}: ~A~@[ ~(~A~) aspect~] ~A~%" (tf-name s8) (mapcar #'tf-name hosts)
              (if p (tf-name (getf p :host)) "none") (getf p :aspect) (transform-name p))))
  (format t "S8_UINT is no host format: ~A~%" (if s8u "it is" "none")))
(let ((n 0) (planned 0))
  (dolist (e *mx-gfx-texfmts*)
    (when (eq (second e) :vertex)
      (let* ((g (texfmt-find (first e))) (plan (isa.vk::vk-plan g :vertex)))
        (incf n)
        (when plan (incf planned))
        (format t "vertex ~3,'0X ~(~A~): ~S -> ~A ~A~%" (third e) (tf-name g) (tf-words g)
                (if plan (tf-name (getf plan :host)) "none") (transform-name plan)))))
  (format t "vertex formats: ~D, ~D with a Vulkan format~%" n planned))
