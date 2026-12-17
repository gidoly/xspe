;; Maxwell TIC texture formats (src/dev/gpu/nvgpu/fmtgfx.lisp, tic.lisp) mapped
;; onto xspe's texture formats (src/core/texfmt.lisp) and Vulkan fallback plans
;; (src/isa/vk/format.lisp): BC1..BC7 (including BC4/BC5 UNORM vs SNORM, BC6H
;; UF16 vs SF16), all 14 ASTC 2D footprints, Y8_VIDEO, E5B9G9R9_SHAREDEXP, and
;; TIC swizzle / data-type decoding.
(in-package :dev.gpu.nvgpu)

(defun tic-check (what got want)
  (format t "~:[FAIL~;ok~] ~A~:[: got ~S, want ~S~;~]~%" (equal got want) what (equal got want) got want))

;; 1. Verify every TIC codec format is registered with distinct codec and decoded fallback
(let ((codecs '(("DXT1"            #x24 2 "BC1_RGBA"   "VK_FORMAT_R8G8B8A8_UNORM")
                ("DXT23"           #x25 2 "BC2"        "VK_FORMAT_R8G8B8A8_UNORM")
                ("DXT45"           #x26 2 "BC3"        "VK_FORMAT_R8G8B8A8_UNORM")
                ("DXN1 UNORM"      #x27 2 "BC4"        "VK_FORMAT_R32_SFLOAT")
                ("DXN1 SNORM"      #x27 1 "BC4_SNORM"  "VK_FORMAT_R32_SFLOAT")
                ("DXN2 UNORM"      #x28 2 "BC5"        "VK_FORMAT_R32G32_SFLOAT")
                ("DXN2 SNORM"      #x28 1 "BC5_SNORM"  "VK_FORMAT_R32G32_SFLOAT")
                ("BC6H_UF16"       #x11 7 "BC6H_UF16"  "VK_FORMAT_R16G16B16A16_SFLOAT")
                ("BC6H_SF16"       #x10 7 "BC6H_SF16"  "VK_FORMAT_R16G16B16A16_SFLOAT")
                ("BC7U"            #x17 2 "BC7"        "VK_FORMAT_R8G8B8A8_UNORM")
                ("E5B9G9R9"        #x20 7 "E5B9G9R9"   "VK_FORMAT_R16G16B16A16_SFLOAT")
                ("ASTC_2D_4X4"     #x40 2 "ASTC_4x4"   "VK_FORMAT_R8G8B8A8_UNORM")
                ("ASTC_2D_5X4"     #x50 2 "ASTC_5x4"   "VK_FORMAT_R8G8B8A8_UNORM")
                ("ASTC_2D_5X5"     #x41 2 "ASTC_5x5"   "VK_FORMAT_R8G8B8A8_UNORM")
                ("ASTC_2D_6X5"     #x51 2 "ASTC_6x5"   "VK_FORMAT_R8G8B8A8_UNORM")
                ("ASTC_2D_6X6"     #x42 2 "ASTC_6x6"   "VK_FORMAT_R8G8B8A8_UNORM")
                ("ASTC_2D_8X5"     #x55 2 "ASTC_8x5"   "VK_FORMAT_R8G8B8A8_UNORM")
                ("ASTC_2D_8X6"     #x52 2 "ASTC_8x6"   "VK_FORMAT_R8G8B8A8_UNORM")
                ("ASTC_2D_8X8"     #x44 2 "ASTC_8x8"   "VK_FORMAT_R8G8B8A8_UNORM")
                ("ASTC_2D_10X5"    #x56 2 "ASTC_10x5"  "VK_FORMAT_R8G8B8A8_UNORM")
                ("ASTC_2D_10X6"    #x57 2 "ASTC_10x6"  "VK_FORMAT_R8G8B8A8_UNORM")
                ("ASTC_2D_10X8"    #x53 2 "ASTC_10x8"  "VK_FORMAT_R8G8B8A8_UNORM")
                ("ASTC_2D_10X10"   #x45 2 "ASTC_10x10" "VK_FORMAT_R8G8B8A8_UNORM")
                ("ASTC_2D_12X10"   #x54 2 "ASTC_12x10" "VK_FORMAT_R8G8B8A8_UNORM")
                ("ASTC_2D_12X12"   #x46 2 "ASTC_12x12" "VK_FORMAT_R8G8B8A8_UNORM"))))
  (dolist (entry codecs)
    (destructuring-bind (label comps rtype want-codec want-vk) entry
      (let* ((code (mx-texture-texfmt (logior comps (ash rtype 7))))
             (tf (and (/= code 0) (texfmt-find code)))
             (dp (and tf (isa.vk:vk-decode-plan tf :texture)))
             (vk-name (and dp (tf-name (getf dp :host)))))
        (tic-check label (list (and tf (tf-codec tf)) vk-name) (list want-codec want-vk))))))

;; 2. Y8_VIDEO (#x1C) mapped as 8-bit single-channel format for UNORM/SNORM/UINT/SINT
(let ((un (mx-texture-texfmt (logior #x1C (ash 2 7))))
      (sn (mx-texture-texfmt (logior #x1C (ash 1 7)))))
  (tic-check "Y8_VIDEO UNORM -> VK_FORMAT_R8_UNORM"
             (and (/= un 0) (tf-name (getf (isa.vk::vk-plan (texfmt-find un) :texture) :host)))
             "VK_FORMAT_R8_UNORM")
  (tic-check "Y8_VIDEO SNORM -> VK_FORMAT_R8_SNORM"
             (and (/= sn 0) (tf-name (getf (isa.vk::vk-plan (texfmt-find sn) :texture) :host)))
             "VK_FORMAT_R8_SNORM"))

;; 3. Decode an ASTC 8x8 sRGB TIC header via mx-tic-texture (with BGRA swizzle)
(let ((tic (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
      (gfx *mx-gfx*))
  ;; word 0: COMPONENTS=#x44 (ASTC_2D_8X8), R/G/B/A_DATA_TYPE=2 (UNORM),
  ;; X_SOURCE=4 (IN_B), Y_SOURCE=3 (IN_G), Z_SOURCE=2 (IN_R), W_SOURCE=5 (IN_A)
  (setf (aref tic 0) (logior #x44 (ash 2 7) (ash 2 10) (ash 2 13) (ash 2 16)
                             (ash 4 19) (ash 3 22) (ash 2 25) (ash 5 28))
        (aref tic 1) #x10000000
        (aref tic 2) (ash 3 21)         ; HEADER_VERSION = SELECT_BLOCKLINEAR (3)
        (aref tic 3) #x00000000
        (aref tic 4) (logior #x0000003F (ash 1 23)) ; width-1=63 (64), TEXTURE_TYPE=TWO_D (1)
        (aref tic 5) (logior #x0000003F (ash 1 31)) ; height-1=63 (64), NORMALIZED_COORDS=1
        (aref tic 7) (ash 1 22))        ; S_R_G_B_CONVERSION=1
  (tic-check "ASTC 8x8 TIC accepted by mx-tic-texture" (mx-tic-texture gfx 0 tic) 1)
  (tic-check "ASTC 8x8 TIC codec" (tf-codec (texfmt-find (gs texture 0 format))) "ASTC_8x8")
  (tic-check "ASTC 8x8 TIC swizzle B G R A"
             (list (gs texture 0 swizzle-r) (gs texture 0 swizzle-g)
                   (gs texture 0 swizzle-b) (gs texture 0 swizzle-a))
             (list (gfx-code component-swizzle b) (gfx-code component-swizzle g)
                   (gfx-code component-swizzle r) (gfx-code component-swizzle a))))

;; 4. Combined depth/stencil texture formats prefer depth+stencil Vulkan formats over float color when available
(let ((ds-hosts (mapcar #'texfmt-find '("VK_FORMAT_R32_SFLOAT" "VK_FORMAT_R32G32_SFLOAT"
                                        "VK_FORMAT_D24_UNORM_S8_UINT" "VK_FORMAT_D32_SFLOAT_S8_UINT"))))
  (dolist (pair '(("MX-TX-Z24S8" "VK_FORMAT_D24_UNORM_S8_UINT")
                  ("MX-TX-S8Z24" "VK_FORMAT_D24_UNORM_S8_UINT")
                  ("MX-TX-ZF32-X24S8" "VK_FORMAT_D32_SFLOAT_S8_UINT")))
    (let* ((tf (texfmt-find (first pair)))
           (plan (and tf (isa.vk::vk-plan-over tf :texture ds-hosts))))
      (tic-check (concatenate 'string (first pair) " -> " (second pair))
                 (and plan (tf-name (getf plan :host)))
                 (second pair)))))
