;; PM4/GCN texture formats under the Vulkan 1.3 spec limits (tests/isa/pm4/tests.cmake, XSPE_VK_PINNED):
;; BC4 and BC5 lack native support under spec limits and fall back to texdec (R32_SFLOAT, R32G32_SFLOAT);
;; vk-texture-channel maps every channel without error and keeps R/G unswapped.

(in-package :isa.vk)

(dolist (name '(isa.pm4::gcn-bc1 isa.pm4::gcn-bc2 isa.pm4::gcn-bc3
                isa.pm4::gcn-bc4 isa.pm4::gcn-bc5 isa.pm4::gcn-bc7))
  (let* ((f (core:texfmt-find name))
         (c (core:tf-code f))
         (dec (vk-decode-format-of c))
         (sw (list (vk-texture-channel c 0)
                   (vk-texture-channel c 1)
                   (vk-texture-channel c 2)
                   (vk-texture-channel c 3))))
    (format t "~(~A~) dec ~D sw ~S~%" name dec sw)))
