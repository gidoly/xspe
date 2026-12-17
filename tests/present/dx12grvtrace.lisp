;;;; dx12grvtrace.lisp - eval/trace test for shared grv -> DXIL presenter shader binding.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun build-dx12-grv-vs ()
  "Build a passthrough grv VS (TEXCOORD0 pos, TEXCOORD1 color -> SV_Position, TEXCOORD0)."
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

(defun build-dx12-grv-ps ()
  "Build a grv PS that swizzles varying slot 1 (r,g,b,a) -> SV_Target0 (0, r, 0, a)."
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

(defun build-dx12-grv-bad-vs ()
  "Build an invalid grv VS containing kill to verify refusal preserves previous binding."
  (isel:grv-reset)
  (let* ((s (isel:grv "state0" :imm 0))
         (k (isel:grv "const" :imm 1)))
    (declare (type u32 s k))
    (setq s (isel:grv "kill" s k))
    (setq s (isel:grv "output" s (isel:grv "input" :imm 0) :imm 0))
    (isel:grv-root s)))

(defun run-dx12-grv-trace-test ()
  (present-dx12-trace-reset t)
  (setq *dx12-trace* (list :start))
  (let ((rc (present-open 64 64 2))
        (p *present*)
        (img (present-target 64 64 (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")))
        (g (make-gfx))
        (vb-off (present-upload 96 16)))
    (declare (type s32 rc) (type u32 img vb-off))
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
    (build-dx12-grv-vs)
    (let* ((vs-ptr (present-dx12-bind-grv-vs g))
           (vs-why (present-dx12-grv-why))
           (vs-bytes (present-dx12-grv-bytes))
           (vs-sz (present-shader-size p vs-ptr)))
      (declare (type u64 vs-ptr) (type u32 vs-why vs-bytes vs-sz))
      (build-dx12-grv-ps)
      (let* ((ps-ptr (present-dx12-bind-grv-ps g))
             (ps-why (present-dx12-grv-why))
             (ps-bytes (present-dx12-grv-bytes))
             (ps-sz (present-shader-size p ps-ptr)))
        (declare (type u64 ps-ptr) (type u32 ps-why ps-bytes ps-sz))
        (build-dx12-grv-bad-vs)
        (let* ((bad-ptr (present-dx12-bind-grv-vs g))
               (bad-why (present-dx12-grv-why))
               (kept (= (gfx-ref g program 0 identity) vs-ptr)))
          (present-frame p)
          (present-clear img 0 0.0 0.0 0.0 1.0 1.0 0 0 0 64 64 1)
          (present-pass g)
          (let ((pso (present-pipeline g)))
            (present-draw g 3 1 0 0 0 0 0 0)
            (present-frame-end p img)
            (present-target-free img)
            (present-close)
            (format t "open=~D vs-ok=~D vs-why=~D vs-sz=~D ps-ok=~D ps-why=~D ps-sz=~D bad-ptr=~D bad-why=~D kept=~D pso-ok=~D~%"
                    rc
                    (if (> vs-ptr 0) 1 0) vs-why (if (and (> vs-bytes 100) (= vs-sz vs-bytes)) 1 0)
                    (if (> ps-ptr 0) 1 0) ps-why (if (and (> ps-bytes 100) (= ps-sz ps-bytes)) 1 0)
                    bad-ptr (if (/= bad-why 0) 1 0) (if kept 1 0) (if (/= pso 0) 1 0))))))))

(run-dx12-grv-trace-test)
