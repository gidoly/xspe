;;;; Pinned Vulkan device features for vk_sampler (samplerFilterMinmax + VK_EXT_custom_border_color).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.vk)

(vk-limits-build :source :device :api "1.3")
(vk-device sampler-anisotropy t)
(vk-device max-sampler-anisotropy 16.0)
(vk-device sampler-filter-minmax t)
(vk-device custom-border-colors t)
(vk-device custom-border-color-without-format t)
(vk-device-extensions "VK_EXT_custom_border_color")
