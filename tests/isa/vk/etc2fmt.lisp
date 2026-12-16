;;;; Guest ETC1/ETC2/EAC texture formats for Vulkan native-pick and decode tests.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :core)

(deftexfmt test-etc1 (:code #x100E0 :usage (:texture) :codec "ETC1" :block (4 4 8) :channels (r g b 1)
                      :props (:endian :little)))
(deftexfmt test-etc2-rgb (:code #x100E1 :usage (:texture) :codec "ETC2_RGB" :block (4 4 8) :channels (r g b 1)
                          :props (:endian :little)))
(deftexfmt test-etc2-rgba (:code #x100E2 :usage (:texture) :codec "ETC2_RGBA" :block (4 4 8) :channels (r g b a)
                           :props (:endian :little)))
(deftexfmt test-etc2-eac-rgba (:code #x100E3 :usage (:texture) :codec "ETC2_EAC_RGBA" :block (4 4 16) :channels (r g b a)
                               :props (:endian :little)))
(deftexfmt test-eac-r11-unorm (:code #x100E4 :usage (:texture) :codec "EAC_R" :block (4 4 8) :channels (r 0 0 1)
                                :props (:endian :little)))
(deftexfmt test-eac-r11-snorm (:code #x100E5 :usage (:texture) :codec "EAC_R_SNORM" :block (4 4 8) :channels (r 0 0 1)
                                :props (:endian :little)))
(deftexfmt test-eac-rg11-unorm (:code #x100E6 :usage (:texture) :codec "EAC_RG" :block (4 4 16) :channels (r g 0 1)
                                 :props (:endian :little)))
(deftexfmt test-eac-rg11-snorm (:code #x100E7 :usage (:texture) :codec "EAC_RG_SNORM" :block (4 4 16) :channels (r g 0 1)
                                 :props (:endian :little)))
