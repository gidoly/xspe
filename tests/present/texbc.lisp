;; texgpu.lisp with the DXT formats only, 8 random blocks each (both of BC1's
;; modes, BC3's two alpha modes), loaded before it: the presenter's GPU decode
;; (present_texbc turns the device's BC1..3 off with --vk-off), whose texels
;; are the exact ones (src/lib/texfmt/bc.lisp). present_texbc_native samples
;; them natively: the device's own BC decoder rounds the interpolated texels its
;; way (measured up to 1 per channel on lavapipe, 2 on RADV, 3/4/5 for BC1/BC2/BC3
;; on NVIDIA RTX 4090), within the Khronos/D3D 3% UNORM8 spec bound (TEXEL_TOL=8)
(in-package :sys.ps3.present)
(eval-when (:compile-toplevel :load-toplevel :execute)
  (setf (symbol-value '*texgpu-bc*) t))     ; texgpu.lisp defines it (nil when alone)
