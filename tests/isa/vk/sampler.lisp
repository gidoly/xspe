;; Sampler reduction mode chaining and unnormalized coordinate VUID clamps (src/isa/vk/sampler.lisp).
;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.vk)

(defvar *m* (make-vk-model))
(defvar *a* (vkm-arena *m*))
(vka-init *a*)
(setq *vk-reference-model* *m*)

(defun emit-case (name fn &optional (force-cmp 0))
  (let ((g (make-gfx)))
    (funcall fn g)
    (vka-reset *a*)
    (let ((pinfo (vk-alloc *a* VkSamplerCreateInfo)))
      (declare (ignore pinfo))
      (vka-reset *a*)
      (let* ((base (vk-alloc *a* VkSamplerCreateInfo))
             (handle (progn (vka-reset *a*) (vk-emit-sampler *a* 1 g 0 force-cmp)))
             (pnext (vk-read *a* VkSamplerCreateInfo base :p-next))
             (stype (if (/= pnext 0) (vk-read *a* VkSamplerReductionModeCreateInfo pnext :s-type) 0))
             (red (if (= stype (vk-value VK_STRUCTURE_TYPE_SAMPLER_REDUCTION_MODE_CREATE_INFO))
                      (vk-read *a* VkSamplerReductionModeCreateInfo pnext :reduction-mode)
                      -1))
             (chain (if (and (/= pnext 0) (/= stype (vk-value VK_STRUCTURE_TYPE_SAMPLER_REDUCTION_MODE_CREATE_INFO)))
                        (vk-read *a* VkSamplerCustomBorderColorCreateInfoEXT pnext :p-next)
                        0))
             (cred (if (/= chain 0) (vk-read *a* VkSamplerReductionModeCreateInfo chain :reduction-mode) -1)))
        (format t "~A: ok=~D pnext=~D red=~D cred=~D unnorm=~D min=~D mag=~D mip=~D u=~D v=~D minlod=~D maxlod=~D aniso=~D cmp=~D~%"
                name (if (/= handle 0) 1 0) (if (/= pnext 0) 1 0) red cred
                (vk-read *a* VkSamplerCreateInfo base :unnormalized-coordinates)
                (vk-read *a* VkSamplerCreateInfo base :min-filter)
                (vk-read *a* VkSamplerCreateInfo base :mag-filter)
                (vk-read *a* VkSamplerCreateInfo base :mipmap-mode)
                (vk-read *a* VkSamplerCreateInfo base :address-mode-u)
                (vk-read *a* VkSamplerCreateInfo base :address-mode-v)
                (f32-bits (vk-read *a* VkSamplerCreateInfo base :min-lod))
                (f32-bits (vk-read *a* VkSamplerCreateInfo base :max-lod))
                (vk-read *a* VkSamplerCreateInfo base :anisotropy-enable)
                (vk-read *a* VkSamplerCreateInfo base :compare-enable))))))

(emit-case "average" (lambda (gfx)
                       (setf (gs sampler 0 reduction) (gfx-code reduction-mode average))))

(emit-case "min" (lambda (gfx)
                   (setf (gs sampler 0 reduction) (gfx-code reduction-mode min))))

(emit-case "max" (lambda (gfx)
                   (setf (gs sampler 0 reduction) (gfx-code reduction-mode max))))

(emit-case "min+border"
           (lambda (gfx)
             (setf (gs sampler 0 reduction) (gfx-code reduction-mode min)
                   (gs sampler 0 address-u) (gfx-code address-mode clamp-to-border))))

(emit-case "unnormalized"
           (lambda (gfx)
             (setf (gs texture 0 unnormalized) 1
                   (gs sampler 0 min-filter) (gfx-code filter nearest)
                   (gs sampler 0 mag-filter) (gfx-code filter linear)
                   (gs sampler 0 mipmap-mode) (gfx-code mipmap-mode linear)
                   (gs sampler 0 address-u) (gfx-code address-mode repeat)
                   (gs sampler 0 address-v) (gfx-code address-mode clamp-to-border)
                   (gs sampler 0 min-lod) 1.0
                   (gs sampler 0 max-lod) 4.0
                   (gs sampler 0 anisotropy) 8.0
                   (gs sampler 0 compare-enable) 1)))

(emit-case "min+cmp"
           (lambda (gfx)
             (setf (gs sampler 0 reduction) (gfx-code reduction-mode min)
                   (gs sampler 0 compare-enable) 1)))

(emit-case "min+force-cmp"
           (lambda (gfx)
             (setf (gs sampler 0 reduction) (gfx-code reduction-mode min)))
           1)

(emit-case "max+force-cmp"
           (lambda (gfx)
             (setf (gs sampler 0 reduction) (gfx-code reduction-mode max)))
           1)
