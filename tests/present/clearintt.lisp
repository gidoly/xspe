;; Verifies vk-format-numeric-kind classification and SPIR-V integer clear shader module creation
;; against the reference Vulkan model (valid under spec limits too).

(in-package :present)

(format t "kinds: unorm ~D uint ~D sint ~D ds ~D~%"
        (vk-format-numeric-kind (vk-value VK_FORMAT_R8G8B8A8_UNORM))
        (vk-format-numeric-kind (vk-value VK_FORMAT_R8G8B8A8_UINT))
        (vk-format-numeric-kind (vk-value VK_FORMAT_R32G32B32A32_SINT))
        (vk-format-numeric-kind (vk-value VK_FORMAT_D24_UNORM_S8_UINT)))

(defvar *model* (make-vk-model))
(setq *present-arena* (vkm-arena *model*)
      *vk-reference-model* *model*)
(present-open 64 32 2)
(let* ((p *present*)
       (dev (pr-device p))
       (uvs (present-shader-module *present-arena* dev 0 1 0))
       (ufs (present-shader-module *present-arena* dev 1 1 0))
       (svs (present-shader-module *present-arena* dev 0 2 0))
       (sfs (present-shader-module *present-arena* dev 2 2 1)))
  (vka-reset *present-arena*)
  (format t "shaders: uvs ~D ufs ~D svs ~D sfs ~D~%"
          (if (/= uvs 0) 1 0) (if (/= ufs 0) 1 0)
          (if (/= svs 0) 1 0) (if (/= sfs 0) 1 0))
  (host-vk-destroy-shader-module dev uvs 0)
  (host-vk-destroy-shader-module dev ufs 0)
  (host-vk-destroy-shader-module dev svs 0)
  (host-vk-destroy-shader-module dev sfs 0)
  (present-close))
