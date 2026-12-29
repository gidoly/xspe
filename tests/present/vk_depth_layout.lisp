;;;; vk_depth_layout.lisp - unit test for present-tex-set-unit depth-RT layout selection.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(setf (symbol-function 'present-surface-vk-format)
      (lambda (code)
        (cond ((= code 1) (vk-value VK_FORMAT_R8G8B8A8_UNORM))
              ((= code 2) (vk-value VK_FORMAT_D32_SFLOAT))
              (t 0))))

(let ((p *present*)
      (c *present-vkcache*)
      (sro (vk-value VK_IMAGE_LAYOUT_SHADER_READ_ONLY_OPTIMAL))
      (dro (vk-value VK_IMAGE_LAYOUT_DEPTH_STENCIL_READ_ONLY_OPTIMAL)))
  (present-targets-reset p)
  ;; Register slot 0 as color RT (image 10, code 1 -> R8G8B8A8_UNORM) and slot 1 as depth RT (image 11, code 2 -> D32_SFLOAT).
  (setf (aref (pr-target-image p) 0) 10
        (aref (pr-target-format p) 0) 1
        (aref (pr-target-image p) 1) 11
        (aref (pr-target-format p) 1) 2
        (pr-target-count p) 2)
  (present-target-img-ht-insert p 0 10)
  (present-target-img-ht-insert p 1 11)
  ;; Unit 0: color RT -> SHADER_READ_ONLY_OPTIMAL
  (present-tex-set-unit 0 100 200 10)
  (unless (= (aref (vkc-layouts c) 0) sro)
    (error "color RT expected layout ~D, got ~D" sro (aref (vkc-layouts c) 0)))
  ;; Unit 1: depth RT -> DEPTH_STENCIL_READ_ONLY_OPTIMAL
  (present-tex-set-unit 1 101 201 11)
  (unless (= (aref (vkc-layouts c) 1) dro)
    (error "depth RT expected layout ~D, got ~D" dro (aref (vkc-layouts c) 1)))
  ;; Unit 2: texture-only image (not in RT table, flags & 8 in present.c) -> SHADER_READ_ONLY_OPTIMAL
  (present-tex-set-unit 2 102 202 12)
  (unless (= (aref (vkc-layouts c) 2) sro)
    (error "texture-only image expected layout ~D, got ~D" sro (aref (vkc-layouts c) 2)))
  ;; Unit 3: image 0 -> SHADER_READ_ONLY_OPTIMAL
  (present-tex-set-unit 3 103 203 0)
  (unless (= (aref (vkc-layouts c) 3) sro)
    (error "image 0 expected layout ~D, got ~D" sro (aref (vkc-layouts c) 3)))
  (format t "present_vk_depth_layout: ok~%"))
