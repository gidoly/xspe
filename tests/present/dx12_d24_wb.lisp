;;;; dx12_d24_wb.lisp - regression test for DX12 float-backed D24_UNORM_S8_UINT depth writeback (#4487).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(defun run-dx12-d24-wb-test ()
  (let ((d24s8 (present:present-dx12gfx-tex-dxf 0 1))
        (d32s8 (present:present-dx12gfx-tex-dxf 0 3))
        (d32f  (present:present-dx12gfx-tex-dxf 0 2))
        (d16   (present:present-dx12gfx-tex-dxf 0 4))
        (gva   #x200000)
        (base  #x2000110000))
    (gmmu-map gva base #x10000 0)
    ;; 1. Native D24S8 driver (probe = 0): D24S8 stays integer, D32S8 uses float path
    (setq present::*present-dx12-d24-wb-is-float* 0)
    (assert (not (present:present-dx12gfx-depth-wb-float-p d24s8)))
    (assert (present:present-dx12gfx-depth-wb-float-p d32s8))
    (assert (not (present:present-dx12gfx-depth-wb-float-p d32f)))
    (assert (not (present:present-dx12gfx-depth-wb-float-p d16)))
    (let ((use-float (present:present-dx12gfx-depth-wb-float-p d24s8)))
      (isel:mxgfx-wb-depth-texel #x15 (+ gva 0) #x00999999 use-float)
      (isel:mxgfx-wb-depth-texel #x15 (+ gva 4) #x00FFFFFF use-float)
      (assert (= (logand (wmem-read 32 (+ base 0)) #xFFFFFF) #x999999))
      (assert (= (logand (wmem-read 32 (+ base 4)) #xFFFFFF) #xFFFFFF)))

    ;; 2. Float-backed D24S8 driver (probe = 1, e.g. vkd3d-proton on AMD): D24S8 takes float path
    (setq present::*present-dx12-d24-wb-is-float* 1)
    (assert (present:present-dx12gfx-depth-wb-float-p d24s8))
    (assert (present:present-dx12gfx-depth-wb-float-p d32s8))
    (assert (not (present:present-dx12gfx-depth-wb-float-p d32f)))
    (assert (not (present:present-dx12gfx-depth-wb-float-p d16)))
    (let ((use-float (present:present-dx12gfx-depth-wb-float-p d24s8)))
      ;; Exact issue #4487 values: 0x3F199999 -> 0x999998, 0.6f (0x3F19999A) -> 0x999999, 1.0f (0x3F800000) -> 0xFFFFFF
      (isel:mxgfx-wb-depth-texel #x15 (+ gva 8)  #x3F199999 use-float)
      (isel:mxgfx-wb-depth-texel #x15 (+ gva 12) #x3F19999A use-float)
      (isel:mxgfx-wb-depth-texel #x15 (+ gva 16) #x3F800000 use-float)
      (isel:mxgfx-wb-depth-texel #x15 (+ gva 20) #x00000000 use-float)
      (isel:mxgfx-wb-depth-texel #x15 (+ gva 24) #x3F000000 use-float)
      (assert (= (logand (wmem-read 32 (+ base 8))  #xFFFFFF) #x999998))
      (assert (= (logand (wmem-read 32 (+ base 12)) #xFFFFFF) #x999999))
      (assert (= (logand (wmem-read 32 (+ base 16)) #xFFFFFF) #xFFFFFF))
      (assert (= (logand (wmem-read 32 (+ base 20)) #xFFFFFF) #x000000))
      (assert (= (logand (wmem-read 32 (+ base 24)) #xFFFFFF) #x800000)))

    ;; 3. S8Z24 (#x14) and Z24S8 (#x16) preserve existing stencil byte when converting float D24
    (wmem-write 32 (+ base 28) #x0000005A)
    (wmem-write 32 (+ base 32) #xA5000000)
    (let ((use-float (present:present-dx12gfx-depth-wb-float-p d24s8)))
      (isel:mxgfx-wb-depth-texel #x14 (+ gva 28) #x3F19999A use-float)
      (isel:mxgfx-wb-depth-texel #x16 (+ gva 32) #x3F800000 use-float)
      (assert (= (wmem-read 32 (+ base 28)) #x9999995A))
      (assert (= (wmem-read 32 (+ base 32)) #xA5FFFFFF))))
  (format t "PASS: present_dx12_d24_wb_lisp~%"))

(run-dx12-d24-wb-test)
