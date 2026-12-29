;;;; dx12grvgpu.lisp - live RTX 4090 D3D12 GPU test compiling graphics shaders via grvdxil.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun dx12-grv-put-vertex (off x y z w r g b a)
  (declare (type u32 off x y z w r g b a))
  (present-put32 off x)
  (present-put32 (wrap 32 (+ off 4)) y)
  (present-put32 (wrap 32 (+ off 8)) z)
  (present-put32 (wrap 32 (+ off 12)) w)
  (present-put32 (wrap 32 (+ off 16)) r)
  (present-put32 (wrap 32 (+ off 20)) g)
  (present-put32 (wrap 32 (+ off 24)) b)
  (present-put32 (wrap 32 (+ off 28)) a)
  0)

(defun dx12-build-grv-vs ()
  "Build passthrough grv VS (TEXCOORD0 pos, TEXCOORD1 color -> SV_Position, TEXCOORD0)."
  (isel:grv-reset)
  (let* ((s  (isel:grv "state0" :imm 0))
         (p0 (isel:grv "input" :imm (+ (ash 0 2) 0)))
         (p1 (isel:grv "input" :imm (+ (ash 0 2) 1)))
         (p2 (isel:grv "input" :imm (+ (ash 0 2) 2)))
         (p3 (isel:grv "input" :imm (+ (ash 0 2) 3)))
         (c0 (isel:grv "input" :imm (+ (ash 1 2) 0)))
         (c1 (isel:grv "input" :imm (+ (ash 1 2) 1)))
         (c2 (isel:grv "input" :imm (+ (ash 1 2) 2)))
         (c3 (isel:grv "input" :imm (+ (ash 1 2) 3))))
    (declare (type u32 s p0 p1 p2 p3 c0 c1 c2 c3))
    (setq s (isel:grv "output" s p0 :imm (+ (ash 0 2) 0)))
    (setq s (isel:grv "output" s p1 :imm (+ (ash 0 2) 1)))
    (setq s (isel:grv "output" s p2 :imm (+ (ash 0 2) 2)))
    (setq s (isel:grv "output" s p3 :imm (+ (ash 0 2) 3)))
    (setq s (isel:grv "output" s c0 :imm (+ (ash 1 2) 0)))
    (setq s (isel:grv "output" s c1 :imm (+ (ash 1 2) 1)))
    (setq s (isel:grv "output" s c2 :imm (+ (ash 1 2) 2)))
    (setq s (isel:grv "output" s c3 :imm (+ (ash 1 2) 3)))
    (isel:grv-root s)))

(defun dx12-build-grv-ps ()
  "Build grv PS mapping input color slot 1 (r,g,b,a) -> SV_Target0 (0, r, 0, a) so red becomes green."
  (isel:grv-reset)
  (let* ((s  (isel:grv "state0" :imm 0))
         (z  (isel:grv "const" :imm 0))
         (r  (isel:grv "input" :imm (+ (ash 1 2) 0)))
         (a  (isel:grv "input" :imm (+ (ash 1 2) 3))))
    (declare (type u32 s z r a))
    (setq s (isel:grv "output" s z :imm (+ (ash 0 2) 0)))
    (setq s (isel:grv "output" s r :imm (+ (ash 0 2) 1)))
    (setq s (isel:grv "output" s z :imm (+ (ash 0 2) 2)))
    (setq s (isel:grv "output" s a :imm (+ (ash 0 2) 3)))
    (isel:grv-root s)))

(declaim (type core:gfx *dx12-grv-gfx*))
(defvar *dx12-grv-gfx* (make-gfx))

(define-entry main "main" ()
  (let ((rc (present-open 64 64 2)))
    (declare (type s32 rc))
    (when (< rc 0)
      (host-write-string "FAIL: present-open") (host-newline)
      (return-from main 1))
    (let* ((p *present*)
           (img (present-target 64 64 (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")))
           (g *dx12-grv-gfx*))
      (declare (type u32 img))
      (when (= img 0)
        (host-write-string "FAIL: present-target") (host-newline)
        (present-close)
        (return-from main 1))
      (present-frame p)
      (dx12-build-grv-vs)
      (let ((vs-ptr (present-dx12-bind-grv-vs g)))
        (declare (type u64 vs-ptr))
        (dx12-build-grv-ps)
        (let ((ps-ptr (present-dx12-bind-grv-ps g))
              (vb-off (present-upload 96 16)))
          (declare (type u64 ps-ptr) (type u32 vb-off))
          (when (or (= vs-ptr 0) (= ps-ptr 0))
            (host-write-string "FAIL: grvdxil shader compile failed") (host-newline)
            (present-target-free img)
            (present-close)
            (return-from main 1))
          ;; Upload red triangle (-0.5,-0.5), (0.5,-0.5), (0.0,0.5) covering (32,32).
          ;; PS swizzles (r,g,b,a) -> (0,r,0,a) producing green (#x00FF00FF).
          (dx12-grv-put-vertex vb-off #xBF000000 #xBF000000 #x00000000 #x3F800000 #x3F800000 #x00000000 #x00000000 #x3F800000)
          (dx12-grv-put-vertex (wrap 32 (+ vb-off 32)) #x3F000000 #xBF000000 #x00000000 #x3F800000 #x3F800000 #x00000000 #x00000000 #x3F800000)
          (dx12-grv-put-vertex (wrap 32 (+ vb-off 64)) #x00000000 #x3F000000 #x00000000 #x3F800000 #x3F800000 #x00000000 #x00000000 #x3F800000)
          (setf (gfx-color-target-count g) 1
                (gfx-ref g color-target 0 format) (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")
                (gfx-ref g attachment 0 view) (present-target-view img)
                (gfx-ref g blend 0 write-enable) 1
                (gfx-ref g blend 0 write-mask) #xF
                (gfx-viewport-count g) 1
                (gfx-ref g viewport 0 x) 0.0
                (gfx-ref g viewport 0 y) 0.0
                (gfx-ref g viewport 0 width) 64.0
                (gfx-ref g viewport 0 height) 64.0
                (gfx-ref g viewport 0 min-depth) 0.0
                (gfx-ref g viewport 0 max-depth) 1.0
                (gfx-scissor-count g) 1
                (gfx-ref g scissor 0 x) 0
                (gfx-ref g scissor 0 y) 0
                (gfx-ref g scissor 0 width) 64
                (gfx-ref g scissor 0 height) 64
                (gfx-primitive-topology g) (gfx-code topology triangle-list)
                (gfx-raster-cull-mode g) (gfx-code cull-mode none)
                (gfx-raster-depth-clip g) 1
                (gfx-vertex-binding-count g) 1
                (gfx-ref g vertex-binding 0 stride) 32
                (gfx-ref g vertex-buffer 0 address) (present-upload-gpu-va vb-off)
                (gfx-ref g vertex-buffer 0 size) 96
                (gfx-ref g vertex-attribute 0 enable) 1
                (gfx-ref g vertex-attribute 0 binding) 0
                (gfx-ref g vertex-attribute 0 format) (dx12-value "DXGI_FORMAT_R32G32B32A32_FLOAT")
                (gfx-ref g vertex-attribute 0 offset) 0
                (gfx-ref g vertex-attribute 1 enable) 1
                (gfx-ref g vertex-attribute 1 binding) 0
                (gfx-ref g vertex-attribute 1 format) (dx12-value "DXGI_FORMAT_R32G32B32A32_FLOAT")
                (gfx-ref g vertex-attribute 1 offset) 16)
          (present-clear-images img 0 0.0 0.0 0.0 1.0 1.0 0 0 0 64 64 1)
          (present-pass-views g)
          (present-pipeline g)
          (present-draw-call g 3 1 0 0 0 0 0 0)
          (let ((end-rc (present-frame-end p img))
                (errs (present-debug-errors))
                (bg (present-pixel 2 2))
                (tri (present-pixel 32 32)))
            (declare (type s32 end-rc errs) (type u32 bg tri))
            (host-write-string "end=") (host-write-dec end-rc)
            (host-write-string " errs=") (host-write-dec errs)
            (host-write-string " bg=#x") (host-write-hex bg 8)
            (host-write-string " tri=#x") (host-write-hex tri 8)
            (host-newline)
            ;; Verify format-less storage-image UAVs (R11G11B10_FLOAT, R10G10B10A2_UNORM, R16G16_FLOAT) with 0 debug errors.
            (let ((f-r11 (dx12-value "DXGI_FORMAT_R11G11B10_FLOAT"))
                  (f-a2b (dx12-value "DXGI_FORMAT_R10G10B10A2_UNORM"))
                  (f-rg16 (dx12-value "DXGI_FORMAT_R16G16_FLOAT")))
              (declare (type u32 f-r11 f-a2b f-rg16))
              (when (or (/= (present-dx12-storage-format f-r11) 12)
                        (/= (present-dx12-storage-format f-a2b) 12)
                        (/= (present-dx12-storage-format f-rg16) 12)
                        (/= (present-dx12-storage-format (dx12-value "DXGI_FORMAT_R16G16_UINT")) 13)
                        (/= (present-dx12-storage-format (dx12-value "DXGI_FORMAT_R16G16_SINT")) 14))
                (host-write-string "FAIL: dx12 storage format table mismatch") (host-newline))
              (let ((u1 (present-target 16 16 f-r11))
                    (u2 (present-target 16 16 f-a2b))
                    (u3 (present-target 16 16 f-rg16)))
                (declare (type u32 u1 u2 u3))
                (present-frame p)
                (present-uav-bind 0 u1 3)
                (present-uav-bind 1 u2 3)
                (present-uav-bind 2 u3 3)
                (present-uavs-unbind)
                (present-flush p)
                (present-wait)
                (when (or (= u1 0) (= u2 0) (= u3 0) (/= (present-debug-errors) 0))
                  (host-write-string "FAIL: dx12 format-less UAV target/debug mismatch") (host-newline))
                (present-target-free u3)
                (present-target-free u2)
                (present-target-free u1)))
            (present-target-free img)
            (present-close)
            (when (or (/= end-rc 0) (/= errs 0) (/= bg #x000000FF) (/= tri #x00FF00FF))
              (host-write-string "FAIL: pixel/debug mismatch") (host-newline)))))))
  0)
