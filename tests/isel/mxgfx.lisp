;;;; mxgfx.lisp - test suite for src/isel/mxgfx.lisp (backend-neutral Maxwell 3D -> core:gfx bridge).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isel)

(host-wmem-reserve 39)

(defconstant +guest+ #x1000000000)
(defconstant +pb+ #x2000)
(defconstant +cb-vs+ #x4000)
(defconstant +cb-fs+ #x5000)
(defconstant +tic-pool+ #x6000)
(defconstant +tsc-pool+ #x7000)
(defconstant +shader-a+ #x8000)
(defconstant +shader-b+ #x9000)
(defconstant +ch+ 7)

(dev.gpu.nvgpu:maxwell-reset)
(dev.gpu.nvgpu:gmmu-map 0 +guest+ #x20000 0)

(defun gput (gva v)
  (wmem-write 32 (dev.gpu.nvgpu:gmmu-translate gva) v))

(defvar *pb-pos* +pb+)
(defvar *words* nil)
(defun emit-w (&rest ws) (setq *words* (append *words* ws)))
(defun emit-reg (m v)
  (emit-w (dev.gpu.nvgpu:pb-header dev.gpu.nvgpu:+pb-increasing+ 0 m 1) v))

(defun run-pb ()
  (let ((va *pb-pos*) (n (length *words*)))
    (loop for x in *words* for i from 0 do (gput (+ va (* 4 i)) x))
    (setq *pb-pos* (+ *pb-pos* (* 4 n)) *words* nil)
    (dev.gpu.nvgpu:maxwell-submit-begin +ch+ 1 0 dev.gpu.nvgpu:+no-syncpt+ 0)
    (dev.gpu.nvgpu:maxwell-submit-entry (logior va (ash n 42)))
    (dev.gpu.nvgpu:maxwell-run 0)))

(defvar *checks* 0)
(defvar *fails* 0)
(defun chk (name cond)
  (setq *checks* (+ *checks* 1))
  (unless cond
    (setq *fails* (+ *fails* 1))
    (format t "FAIL: ~A~%" name)))

;;; ---- 1. Bind 3D class & program full Maxwell 3D register state via pushbuffer ----------------------

;; Bind subchannel 0 to 3D class
(emit-reg dev.gpu.nvgpu:+p-bind-object+ dev.gpu.nvgpu:+class-3d+)

;; Surface clip: 1280x720 at (0, 0)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-surface-clip-horizontal)
          (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::set-surface-clip-horizontal (dev.gpu.nvgpu::x 0) (dev.gpu.nvgpu::width 1280)))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-surface-clip-vertical)
          (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::set-surface-clip-vertical (dev.gpu.nvgpu::y 0) (dev.gpu.nvgpu::height 720)))

;; Color target 0: A8B8G8R8 block-linear (bh=4, bd=0), layers=2, addr=0x20000000
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-color-target-a 0) 0)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-color-target-b 0) #x20000000)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-color-target-width 0) 1280)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-color-target-height 0) 720)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-color-target-format 0)
          (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-color-target-format dev.gpu.nvgpu::v dev.gpu.nvgpu::a8b8g8r8))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-color-target-memory 0)
          (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::set-color-target-memory
                        (dev.gpu.nvgpu::block-height 4) (dev.gpu.nvgpu::block-depth 0)
                        (dev.gpu.nvgpu::layout dev.gpu.nvgpu::blocklinear)))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-color-target-third-dimension 0) 2)

;; Color target 1: R32U (uint) linear pitch=5120, addr=0x21000000
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-color-target-a 1) 0)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-color-target-b 1) #x21000000)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-color-target-width 1) 5120)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-color-target-height 1) 720)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-color-target-format 1)
          (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-color-target-format dev.gpu.nvgpu::v dev.gpu.nvgpu::ru32))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-color-target-memory 1)
          (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::set-color-target-memory (dev.gpu.nvgpu::layout dev.gpu.nvgpu::pitch)))

(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-ct-select)
          (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::set-ct-select (dev.gpu.nvgpu::target-count 2)
                        (dev.gpu.nvgpu::target0 0) (dev.gpu.nvgpu::target1 1)))

;; Depth-stencil target: Z24S8 block-linear (bh=3, bd=0), addr=0x30000000
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-zt-select) 1)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-zt-a) 0)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-zt-b) #x30000000)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-zt-format)
          (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-zt-format dev.gpu.nvgpu::v dev.gpu.nvgpu::z24s8))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-zt-size-a) 1280)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-zt-block-size)
          (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::set-zt-block-size (dev.gpu.nvgpu::height 3) (dev.gpu.nvgpu::depth 0)))

;; Viewport 0: scale (640, 360, 0.5), offset (640, 360, 0.5), swizzle +x -y +z +w, z-clip [-w, w]
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-viewport-scale-offset) 1)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-viewport-z-clip)
          (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-viewport-z-clip dev.gpu.nvgpu::range dev.gpu.nvgpu::negative-w-to-positive-w))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-viewport-scale-x 0) (f32-bits 640.0))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-viewport-scale-y 0) (f32-bits 360.0))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-viewport-scale-z 0) (f32-bits 0.5))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-viewport-offset-x 0) (f32-bits 640.0))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-viewport-offset-y 0) (f32-bits 360.0))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-viewport-offset-z 0) (f32-bits 0.5))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-viewport-coordinate-swizzle 0)
          (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::set-viewport-coordinate-swizzle
                        (dev.gpu.nvgpu::x dev.gpu.nvgpu::pos-x) (dev.gpu.nvgpu::y dev.gpu.nvgpu::neg-y)
                        (dev.gpu.nvgpu::z dev.gpu.nvgpu::pos-z) (dev.gpu.nvgpu::w dev.gpu.nvgpu::pos-w)))

;; Scissor 0 enabled: [10, 650) x [20, 380); Scissor 1 disabled
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-scissor-enable 0) 1)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-scissor-horizontal 0)
          (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::set-scissor-horizontal (dev.gpu.nvgpu::xmin 10) (dev.gpu.nvgpu::xmax 650)))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-scissor-vertical 0)
          (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::set-scissor-vertical (dev.gpu.nvgpu::ymin 20) (dev.gpu.nvgpu::ymax 380)))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-scissor-enable 1) 0)

;; Rasterizer: enabled, cull back, CW + flip-y -> CCW, fill front / line back, line width 2.5, point size 4.0
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-raster-enable) 1)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::ogl-set-cull) 1)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::ogl-set-cull-face)
          (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::ogl-set-cull-face dev.gpu.nvgpu::v dev.gpu.nvgpu::back))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::ogl-set-front-face)
          (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::ogl-set-front-face dev.gpu.nvgpu::v dev.gpu.nvgpu::cw))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-window-origin)
          (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::set-window-origin (dev.gpu.nvgpu::mode 1) (dev.gpu.nvgpu::flip-y 1)))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-front-polygon-mode)
          (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-front-polygon-mode dev.gpu.nvgpu::v dev.gpu.nvgpu::fill))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-back-polygon-mode)
          (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-back-polygon-mode dev.gpu.nvgpu::v dev.gpu.nvgpu::line))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-anti-aliased-line) 1)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-line-width-float) (f32-bits 2.5))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-point-size) (f32-bits 4.0))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-poly-offset-fill) 1)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-depth-bias) (f32-bits 1.5))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-slope-scale-depth-bias) (f32-bits 2.0))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-anti-alias)
          (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-anti-alias dev.gpu.nvgpu::samples dev.gpu.nvgpu::mode-2x2))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-anti-alias-alpha-control)
          (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::set-anti-alias-alpha-control (dev.gpu.nvgpu::alpha-to-coverage 1)))

;; Depth & two-sided stencil & alpha test
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-depth-test) 1)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-depth-write) 1)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-depth-func)
          (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-depth-func dev.gpu.nvgpu::v dev.gpu.nvgpu::ogl-lequal))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-depth-bounds-test) 1)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-depth-bounds-min) (f32-bits 0.125))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-depth-bounds-max) (f32-bits 0.875))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-stencil-test) 1)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-two-sided-stencil-test) 1)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-stencil-func)
          (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-stencil-func dev.gpu.nvgpu::v dev.gpu.nvgpu::ogl-equal))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-stencil-op-zpass)
          (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-stencil-op-zpass dev.gpu.nvgpu::v dev.gpu.nvgpu::ogl-replace))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-stencil-func-ref) #x5A)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-stencil-mask) #xF0)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-back-stencil-func)
          (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-back-stencil-func dev.gpu.nvgpu::v dev.gpu.nvgpu::ogl-notequal))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-back-stencil-op-fail)
          (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-back-stencil-op-fail dev.gpu.nvgpu::v dev.gpu.nvgpu::ogl-invert))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-back-stencil-func-ref) #xA5)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-alpha-test) 1)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-alpha-func)
          (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-alpha-func dev.gpu.nvgpu::v dev.gpu.nvgpu::ogl-greater))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-alpha-ref) (f32-bits 0.5))

;; Blend: per-target enabled, RT0 alpha blend (src-alpha / 1-src-alpha), write-mask 0x7, blend-const
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-blend-state-per-target) 1)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-blend 0) 1)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-blend-per-target-color-op 0)
          (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-blend-per-target-color-op dev.gpu.nvgpu::v dev.gpu.nvgpu::ogl-func-add))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-blend-per-target-color-source-coeff 0)
          (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-blend-per-target-color-source-coeff dev.gpu.nvgpu::v dev.gpu.nvgpu::ogl-src-alpha))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-blend-per-target-color-dest-coeff 0)
          (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-blend-per-target-color-dest-coeff dev.gpu.nvgpu::v dev.gpu.nvgpu::ogl-one-minus-src-alpha))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-ct-write 0)
          (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::set-ct-write (dev.gpu.nvgpu::r-enable 1) (dev.gpu.nvgpu::g-enable 1)
                        (dev.gpu.nvgpu::b-enable 1) (dev.gpu.nvgpu::a-enable 0)))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-blend-const-red) (f32-bits 0.25))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-blend-const-alpha) (f32-bits 0.75))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-logic-op) 1)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-logic-op-func)
          (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-logic-op-func dev.gpu.nvgpu::v dev.gpu.nvgpu::xor))

;; Programs: region 0x100000, VertexA at +0x100, VertexB at +0x200, Fragment at +0x400
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-program-region-a) 0)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-program-region-b) #x100000)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-pipeline-shader 0) 1)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-pipeline-program 0) #x100)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-pipeline-shader 1) 1)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-pipeline-program 1) #x200)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-pipeline-shader 5) 1)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-pipeline-program 5) #x400)

;; Vertex stream 0 (stride 32, vertex rate) & stream 1 (stride 16, instanced divisor 2)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-vertex-stream-a-format 0)
          (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::set-vertex-stream-a-format (dev.gpu.nvgpu::enable 1) (dev.gpu.nvgpu::stride 32)))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-vertex-stream-a-location-b 0) #x400000)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-vertex-stream-limit-a-b 0) #x4003FF)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-vertex-stream-a-format 1)
          (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::set-vertex-stream-a-format (dev.gpu.nvgpu::enable 1) (dev.gpu.nvgpu::stride 16)))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-vertex-stream-instance-a 1) 1)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-vertex-stream-a-frequency 1) 2)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-vertex-stream-a-location-b 1) #x410000)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-vertex-stream-limit-a-b 1) #x4100FF)

;; Vertex attributes: 0 = R32G32B32 float, 1 = R32 uint, 2 = R16G16 sint
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-vertex-attribute-a 0)
          (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::set-vertex-attribute-a (dev.gpu.nvgpu::stream 0) (dev.gpu.nvgpu::offset 0)
                        (dev.gpu.nvgpu::source dev.gpu.nvgpu::active)
                        (dev.gpu.nvgpu::component-bit-widths dev.gpu.nvgpu::r32-g32-b32)
                        (dev.gpu.nvgpu::numerical-type dev.gpu.nvgpu::num-float)))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-vertex-attribute-a 1)
          (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::set-vertex-attribute-a (dev.gpu.nvgpu::stream 0) (dev.gpu.nvgpu::offset 12)
                        (dev.gpu.nvgpu::source dev.gpu.nvgpu::active)
                        (dev.gpu.nvgpu::component-bit-widths dev.gpu.nvgpu::r32)
                        (dev.gpu.nvgpu::numerical-type dev.gpu.nvgpu::num-uint)))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-vertex-attribute-a 2)
          (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::set-vertex-attribute-a (dev.gpu.nvgpu::stream 1) (dev.gpu.nvgpu::offset 0)
                        (dev.gpu.nvgpu::source dev.gpu.nvgpu::active)
                        (dev.gpu.nvgpu::component-bit-widths dev.gpu.nvgpu::r16-g16)
                        (dev.gpu.nvgpu::numerical-type dev.gpu.nvgpu::num-sint)))

;; Index buffer: u16, primitive restart enabled with 0xFFFF
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-index-buffer-b) #x500000)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-index-buffer-d) #x5001FF)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-index-buffer-e)
          (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-index-buffer-e dev.gpu.nvgpu::index-size dev.gpu.nvgpu::two-bytes))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-da-primitive-restart) 1)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-da-primitive-restart-index) #xFFFF)

;; Constant buffers: bind VS bank 1 at +cb-vs+ (256B) and FS bank 2 at +cb-fs+ (256B)
(gput (+ +cb-vs+ 8) #x00300005)   ; word 2: tic=5, tsc=3
(gput (+ +cb-vs+ 16) #xDEA00005)  ; word 4: w1 (top 12 bits dirty, low 20 bits = 5)
(gput (+ +cb-vs+ 20) #x0030BEEF)  ; word 5: w2 (top 12 bits = 3, low 20 bits dirty)
(gput (+ +cb-vs+ 24) #xFFF00000)  ; word 6: w3 (top-12-bit mask)
(gput (+ +cb-fs+ 12) #x00100002)  ; word 3: tic=2, tsc=1
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-constant-buffer-selector-a) 256)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-constant-buffer-selector-b) 0)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-constant-buffer-selector-c) +cb-vs+)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::bind-group-constant-buffer 0)
          (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::bind-group-constant-buffer (dev.gpu.nvgpu::valid dev.gpu.nvgpu::true) (dev.gpu.nvgpu::shader-slot 1)))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-constant-buffer-selector-c) +cb-fs+)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::bind-group-constant-buffer 4)
          (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::bind-group-constant-buffer (dev.gpu.nvgpu::valid dev.gpu.nvgpu::true) (dev.gpu.nvgpu::shader-slot 2)))

;; TIC/TSC pools for mxgfx-sync-texture
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-tex-header-pool-a) 0)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-tex-header-pool-b) +tic-pool+)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-tex-header-pool-c) 16)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-tex-sampler-pool-a) 0)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-tex-sampler-pool-b) +tsc-pool+)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-tex-sampler-pool-c) 16)

;; Clear values & control
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-color-clear-value 0) (f32-bits 0.1))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-color-clear-value 1) (f32-bits 0.2))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-color-clear-value 2) (f32-bits 0.3))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-color-clear-value 3) (f32-bits 1.0))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-z-clear-value) (f32-bits 1.0))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-stencil-clear-value) #x33)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-clear-surface-control)
          (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::set-clear-surface-control
                        (dev.gpu.nvgpu::use-scissor0 dev.gpu.nvgpu::true)
                        (dev.gpu.nvgpu::respect-stencil-mask dev.gpu.nvgpu::true)))

(run-pb)

;;; ---- 2. Sync into a fresh core:gfx struct and verify every group -----------------------------------

(defparameter *g* (make-gfx))
(mxgfx-sync +ch+ *g* (gfx-code topology triangle-list))

;; Targets & pass
(chk "rt-count" (= (gfx-ref *g* color-target count) 2))
(chk "rt0-addr" (= (gfx-ref *g* attachment 0 address) #x20000000))
(chk "rt0-bl" (= (gfx-ref *g* attachment 0 layout) (gfx-code texture-layout block-linear)))
(chk "rt0-tile" (= (gfx-ref *g* attachment 0 tile-mode) 4))
(chk "rt1-addr" (= (gfx-ref *g* attachment 1 address) #x21000000))
(chk "rt1-lin" (= (gfx-ref *g* attachment 1 layout) (gfx-code texture-layout linear)))
(chk "rt1-pitch" (= (gfx-ref *g* attachment 1 pitch) 5120))
(chk "zt-addr" (= (gfx-ref *g* depth-attachment address) #x30000000))
(chk "zt-stencil" (/= (gfx-ref *g* depth-target stencil-format) 0))
(chk "pass-dims" (and (= (gfx-ref *g* pass width) 1280) (= (gfx-ref *g* pass height) 720)
                      (= (gfx-ref *g* pass layers) 2)))

;; Viewports & scissors (before normalization: -y swizzle gives y=720, height=-720)
(chk "vp0-neg-y" (and (= (f32-bits (gfx-ref *g* viewport 0 y)) (f32-bits 720.0))
                      (= (f32-bits (gfx-ref *g* viewport 0 height)) (f32-bits -720.0))))
(chk "vp0-depth" (and (= (f32-bits (gfx-ref *g* viewport 0 min-depth)) (f32-bits 0.0))
                      (= (f32-bits (gfx-ref *g* viewport 0 max-depth)) (f32-bits 1.0))))
(chk "vp-neg1" (= (gfx-ref *g* raster depth-negative-one) 1))
(chk "sc0" (and (= (gfx-ref *g* scissor 0 x) 10) (= (gfx-ref *g* scissor 0 y) 20)
                (= (gfx-ref *g* scissor 0 width) 640) (= (gfx-ref *g* scissor 0 height) 360)))
(chk "sc1-off" (and (= (gfx-ref *g* scissor 1 width) #x10000) (= (gfx-ref *g* scissor 1 height) #x10000)))

;; Viewport normalization helper
(defparameter *g-norm* (make-gfx))
(mxgfx-copy *g-norm* *g*)
(mxgfx-normalize-viewports *g-norm*)
(chk "vp0-norm" (and (= (f32-bits (gfx-ref *g-norm* viewport 0 y)) (f32-bits 0.0))
                     (= (f32-bits (gfx-ref *g-norm* viewport 0 height)) (f32-bits 720.0))))

;; Raster, depth-bias, multisample
(chk "rs-cull" (= (gfx-ref *g* raster cull-mode) (gfx-code cull-mode back)))
(chk "rs-front-flipped" (= (gfx-ref *g* raster front-face) (gfx-code front-face counter-clockwise)))
(chk "rs-poly" (and (= (gfx-ref *g* raster polygon-mode-front) (gfx-code polygon-mode fill))
                    (= (gfx-ref *g* raster polygon-mode-back) (gfx-code polygon-mode line))))
(chk "rs-line-point" (and (= (f32-bits (gfx-ref *g* raster line-width)) (f32-bits 2.5))
                          (= (f32-bits (gfx-ref *g* raster point-size)) (f32-bits 4.0))))
(chk "rs-bias" (and (= (gfx-ref *g* depth-bias enable) 1)
                    (= (f32-bits (gfx-ref *g* depth-bias constant)) (f32-bits 1.5))
                    (= (f32-bits (gfx-ref *g* depth-bias slope)) (f32-bits 2.0))))
(chk "ms-4x" (and (= (gfx-ref *g* multisample samples) 4) (= (gfx-ref *g* multisample alpha-to-coverage) 1)))

;; Depth & two-sided stencil
(chk "depth-test" (and (= (gfx-ref *g* depth test) 1) (= (gfx-ref *g* depth write) 1)
                       (= (gfx-ref *g* depth compare) (gfx-code compare-op less-or-equal))
                       (= (gfx-ref *g* depth bounds-test) 1)))
(chk "stencil-front" (and (= (gfx-ref *g* stencil test) 1)
                          (= (gfx-ref *g* stencil-face 0 compare) (gfx-code compare-op equal))
                          (= (gfx-ref *g* stencil-face 0 pass-op) (gfx-code stencil-op replace))
                          (= (gfx-ref *g* stencil-face 0 reference) #x5A)
                          (= (gfx-ref *g* stencil-face 0 write-mask) #xF0)))
(chk "stencil-back" (and (= (gfx-ref *g* stencil-face 1 compare) (gfx-code compare-op not-equal))
                         (= (gfx-ref *g* stencil-face 1 fail-op) (gfx-code stencil-op invert))
                         (= (gfx-ref *g* stencil-face 1 reference) #xA5)))
(chk "alpha-test" (and (= (gfx-ref *g* alpha-test enable) 1)
                       (= (gfx-ref *g* alpha-test compare) (gfx-code compare-op greater))
                       (= (f32-bits (gfx-ref *g* alpha-test reference)) (f32-bits 0.5))))

;; Blend & logic-op
(chk "blend0" (and (= (gfx-ref *g* blend 0 enable) 1)
                   (= (gfx-ref *g* blend 0 src-color) (gfx-code blend-factor src-alpha))
                   (= (gfx-ref *g* blend 0 dst-color) (gfx-code blend-factor one-minus-src-alpha))
                   (= (gfx-ref *g* blend 0 write-mask) 7)))
(chk "blend-const" (and (= (f32-bits (gfx-ref *g* blend-constant r)) (f32-bits 0.25))
                        (= (f32-bits (gfx-ref *g* blend-constant a)) (f32-bits 0.75))))
(chk "logic-op" (and (= (gfx-ref *g* logic-op enable) 1) (= (gfx-ref *g* logic-op op) (gfx-code logic-op xor))))

;; Programs, vertex input, index buffer
(chk "progs" (and (= (gfx-ref *g* program (gfx-code shade-stage vertex) prefix) #x100100)
                  (= (gfx-ref *g* program (gfx-code shade-stage vertex) identity) #x100200)
                  (= (gfx-ref *g* program (gfx-code shade-stage fragment) identity) #x100400)))
(chk "vb" (and (= (gfx-ref *g* vertex-binding count) 2)
               (= (gfx-ref *g* vertex-binding 0 stride) 32)
               (= (gfx-ref *g* vertex-binding 1 input-rate) (gfx-code input-rate instance))
               (= (gfx-ref *g* vertex-binding 1 divisor) 2)
               (= (gfx-ref *g* vertex-buffer 0 size) #x400)))
(chk "idx" (and (= (gfx-ref *g* index address) #x500000)
                (= (gfx-ref *g* index size) #x200)
                (= (gfx-ref *g* index type) (gfx-code index-type uint16))
                (= (gfx-ref *g* primitive restart) 1)
                (= (gfx-ref *g* primitive restart-index) #xFFFF)))

;;; ---- 3. Operations: draw, draw-indirect, clear-surface, flip, render-off ---------------------------

(let ((s0 (gfx-ref *g* draw serial))
      (tri (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::begin dev.gpu.nvgpu::op dev.gpu.nvgpu::triangles)))
  (chk "draw-direct" (and (= (mxgfx-draw +ch+ *g* 0 tri 3 36 2 0 5) 1)
                          (= (gfx-ref *g* draw serial) (+ s0 1))
                          (= (gfx-ref *g* draw kind) (gfx-code draw-kind direct))
                          (= (gfx-ref *g* draw count) 36)
                          (= (gfx-ref *g* draw instances) 2)
                          (= (gfx-ref *g* draw first) 3)
                          (= (gfx-ref *g* draw first-instance) 5)))
  (chk "draw-indexed" (and (= (mxgfx-draw +ch+ *g* 1 tri 6 120 1 #xFFFFFFFC 0) 1)
                           (= (gfx-ref *g* draw serial) (+ s0 2))
                           (= (gfx-ref *g* draw kind) (gfx-code draw-kind indexed))
                           (= (gfx-ref *g* draw vertex-offset) -4)))
  (chk "draw-indirect" (and (= (mxgfx-draw-indirect +ch+ *g* 1 tri #x700000 64 4 20) 1)
                            (= (gfx-ref *g* draw serial) (+ s0 3))
                            (= (gfx-ref *g* draw kind) (gfx-code draw-kind indexed-indirect))
                            (= (gfx-ref *g* draw buffer) #x700000)
                            (= (gfx-ref *g* draw offset) 64)
                            (= (gfx-ref *g* draw draw-count) 4)
                            (= (gfx-ref *g* draw stride) 20))))

;; Clear surface with scissor0 clip, RGBA mask 0x5 (R+B), Z+S, layer 1, respect stencil mask 0xF0
(let ((cs (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::clear-surface
                        (dev.gpu.nvgpu::z-enable 1) (dev.gpu.nvgpu::stencil-enable 1)
                        (dev.gpu.nvgpu::r-enable 1) (dev.gpu.nvgpu::g-enable 0)
                        (dev.gpu.nvgpu::b-enable 1) (dev.gpu.nvgpu::a-enable 0)
                        (dev.gpu.nvgpu::mrt-select 0) (dev.gpu.nvgpu::rt-array-index 1))))
  (chk "clear-surface" (and (= (mxgfx-clear-surface +ch+ *g* cs) 1)
                            (= (gfx-ref *g* clear aspects) 7)
                            (= (gfx-ref *g* clear write-mask) 5)
                            (= (gfx-ref *g* clear stencil-mask) #xF0)
                            (= (gfx-ref *g* clear layer) 1)
                            (= (gfx-ref *g* clear x) 10) (= (gfx-ref *g* clear y) 20)
                            (= (gfx-ref *g* clear width) 640) (= (gfx-ref *g* clear height) 360))))

;; Render enable override = NEVER_RENDER suppresses draws & clears
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-render-enable-override)
          (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-render-enable-override dev.gpu.nvgpu::mode dev.gpu.nvgpu::never-render))
(run-pb)
(let ((ds (gfx-ref *g* draw serial)) (cs (gfx-ref *g* clear serial)))
  (chk "render-off-draw" (and (= (mxgfx-draw +ch+ *g* 0 4 0 3 1 0 0) 0) (= (gfx-ref *g* draw serial) ds)))
  (chk "render-off-clear" (and (= (mxgfx-clear-surface +ch+ *g* #x3F) 0) (= (gfx-ref *g* clear serial) cs))))

;; Flip with NvColorFormat -> canonical texfmt
(mxgfx-flip *g* 1 #x20000000 1280 720 5120 1)
(chk "flip-event" (and (= (gfx-ref *g* flip buffer) 1)
                       (= (gfx-ref *g* flip address) #x20000000)
                       (= (gfx-ref *g* flip width) 1280)
                       (= (gfx-ref *g* flip height) 720)
                       (= (gfx-ref *g* flip format) (mxgfx-nv-color-texfmt 1))
                       (/= (gfx-ref *g* flip format) 0)))

;;; ---- 4. Interface helpers: numeric types, bindless tags, mip geometry, hashing ---------------------

;; attr0=float(0), attr1=uint(1), attr2=sint(2) -> bits: (1<<2) | (2<<4) = 0x24
(chk "attr-types" (= (mxgfx-attr-types *g*) #x24))
;; rt0=unorm(0), rt1=uint(1) -> bits: (1<<2) = 0x4
(chk "rt-types" (= (mxgfx-rt-types *g*) #x4))
(chk "idx-bytes" (and (= (mxgfx-index-bytes (gfx-code index-type uint8)) 1)
                      (= (mxgfx-index-bytes (gfx-code index-type uint16)) 2)
                      (= (mxgfx-index-bytes (gfx-code index-type uint32)) 4)))
(chk "topo-direct" (and (= (mxgfx-topology-direct-p (gfx-code topology triangle-list)) 1)
                        (= (mxgfx-topology-direct-p (gfx-code topology patch-list)) 0)
                        (= (mxgfx-topology-direct-p (gfx-code topology triangle-list-with-adjacency)) 0)))

;; Bindless handle tags & constant-buffer evaluation
(let* ((t-vs (mxgfx-btag-make 1 0 1 2 0 0 0))           ; VS c[1][8] = 0x00300005
       (t-fs (mxgfx-btag-make 1 0 2 3 0 0 0))           ; FS c[2][12] = 0x00100002
       (t-imm (mxgfx-btag-make 3 0 0 0 0 0 #x00000010))
       (t-or (mxgfx-combine-tags 0 t-vs t-imm))
       (t-add (mxgfx-combine-tags 1 t-fs t-imm)))
  (chk "cbuf-vs" (= (mxgfx-eval-bindless *g* (gfx-code shade-stage vertex) t-vs) #x00300005))
  (chk "cbuf-fs" (= (mxgfx-eval-bindless *g* (gfx-code shade-stage fragment) t-fs) #x00100002))
  (chk "btag-or" (= (mxgfx-eval-bindless *g* (gfx-code shade-stage vertex) t-or) #x00300015))
  (chk "btag-add" (= (mxgfx-eval-bindless *g* (gfx-code shade-stage fragment) t-add) #x00100012))
  ;; mode 5 (masked word), masked mode 2/4, and mode 6 (3-word a|(b&c))
  (let* ((t-m5 (mxgfx-btag-make 5 0 1 2 0 0 #x000FFFFF))
         (t-m2 (logior (ash 3 57) (mxgfx-btag-make 2 0 1 4 1 5 0)))
         (t-m4 (logior (ash 2 57) (mxgfx-btag-make 4 0 1 2 0 0 #x00500000)))
         (t-m6-m1 (core:htag-make3 1 1 4 1 5 1 6))
         (t-m6-m0 (core:htag-make3 0 1 4 1 5 1 6)))
    (chk "btag-mode5" (= (mxgfx-eval-bindless *g* (gfx-code shade-stage vertex) t-m5) #x00000005))
    (chk "btag-mode2-masked" (= (mxgfx-eval-bindless *g* (gfx-code shade-stage vertex) t-m2) #x00300005))
    (chk "btag-mode4-masked" (= (mxgfx-eval-bindless *g* (gfx-code shade-stage vertex) t-m4) #x00500005))
    (chk "btag-mode6-m1" (= (mxgfx-eval-bindless *g* (gfx-code shade-stage vertex) t-m6-m1) #x00300005))
    (chk "btag-mode6-m0" (= (mxgfx-eval-bindless *g* (gfx-code shade-stage vertex) t-m6-m0) #xDEB00005))))

;; Mip block-height/depth shrinking & target span
(chk "mip-bh" (and (= (mxgfx-mip-bh 4 256 0) 4) (= (mxgfx-mip-bh 4 32 1) 2) (= (mxgfx-mip-bh 4 4 2) 0)))
(chk "mip-bd" (and (= (mxgfx-mip-bd 3 8 0) 3) (= (mxgfx-mip-bd 3 2 1) 1) (= (mxgfx-mip-bd 3 2 0) 1) (= (gfx-bl-level-bd 2 3 0) 1) (= (mxgfx-mip-bh 4 1 0) 0)))
(chk "span-lin" (= (mxgfx-target-span 1280 720 5120 (gfx-code texture-layout linear) 0 4) (* 5120 720)))
(chk "span-bl" (> (mxgfx-target-span 1280 720 5120 (gfx-code texture-layout block-linear) 4 4) 0))

;; 32-unit stage ranges (FS 0..27, VS 28..31) & full 56-bit FS / 8-bit VS tex-types key discrimination
(multiple-value-bind (fb fc) (mxgfx-stage-unit-range (gfx-code shade-stage fragment))
  (multiple-value-bind (vb vc) (mxgfx-stage-unit-range (gfx-code shade-stage vertex))
    (chk "stage-unit-range-32" (and (= fb 0) (= fc 28) (= vb 28) (= vc 4)))))
(chk "prog-key-fs-unit24"
     (/= (mxgfx-prog-key (gfx-code shade-stage fragment) #x1234 0)
         (mxgfx-prog-key (gfx-code shade-stage fragment) #x1234 (ash 1 48))))
(chk "prog-key-vs-unit29"
     (/= (mxgfx-prog-key (gfx-code shade-stage vertex) #x1234 0)
         (mxgfx-prog-key (gfx-code shade-stage vertex) #x1234 (ash 1 58))))

;; Program hashing
(gput +shader-b+ #x11223344)
(gput (+ +shader-b+ 4) #x55667788)
(gput +shader-a+ #xAABBCCDD)
(let ((h-single (mxgfx-program-hash +shader-b+ 2 0 0))
      (h-dual (mxgfx-program-hash +shader-b+ 2 +shader-a+ 1)))
  (chk "prog-hash" (and (/= h-single 0) (/= h-dual 0) (/= h-single h-dual))))

;; Texture sync out-of-range pool index yields 1x1 zero-swizzled null texture cleanly (no OOB read)
(chk "tex-oob-refuse" (and (= (mxgfx-sync-texture +ch+ *g* 0 #x000000FF) 1)
                           (= (gfx-ref *g* texture 0 enable) 1)
                           (= (gfx-ref *g* texture 0 address) 0)
                           (= (gfx-ref *g* texture 0 width) 1)
                           (= (gfx-ref *g* texture 0 swizzle-r) (gfx-code component-swizzle zero))))

;;; ---- 5. Wave 2 extensions: 32 vertex attributes, swizzle, conservative, stream-out, condition, array/buffer textures, dispatch

;; 32 vertex attributes: attr 17 = ru32 (uint), attr 18 = r32i (sint) -> bits 34..35 = 1, 36..37 = 2
(setf (gfx-ref *g* vertex-attribute 17 enable) 1
      (gfx-ref *g* vertex-attribute 17 binding) 1
      (gfx-ref *g* vertex-attribute 17 format)
      (dev.gpu.nvgpu::mx-color-texfmt (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-color-target-format dev.gpu.nvgpu::v dev.gpu.nvgpu::ru32))
      (gfx-ref *g* vertex-attribute 18 enable) 1
      (gfx-ref *g* vertex-attribute 18 binding) 1
      (gfx-ref *g* vertex-attribute 18 format)
      (dev.gpu.nvgpu::mx-color-texfmt (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-color-target-format dev.gpu.nvgpu::v dev.gpu.nvgpu::rs32)))
(chk "attr32-types" (= (mxgfx-attr-types *g*) (logior #x24 (ash 1 34) (ash 2 36))))

;; Wave 2 viewport swizzle (+y, +x, -z, +w), conservative raster, stream-out, and conditional render
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-viewport-coordinate-swizzle 0)
          (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::set-viewport-coordinate-swizzle
                        (dev.gpu.nvgpu::x dev.gpu.nvgpu::pos-y) (dev.gpu.nvgpu::y dev.gpu.nvgpu::pos-x)
                        (dev.gpu.nvgpu::z dev.gpu.nvgpu::neg-z) (dev.gpu.nvgpu::w dev.gpu.nvgpu::pos-w)))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-conservative-raster) 1)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-stream-output) 1)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-stream-out-buffer-enable 0) 1)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-stream-out-buffer-address-a 0) #x1)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-stream-out-buffer-address-b 0) #x40000000)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-stream-out-buffer-size 0) 8192)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-stream-out-buffer-load-write-pointer 0) 64)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-stream-out-control-stride 0) 32)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-render-enable-a) #x2)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-render-enable-b) #x50000000)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-render-enable-c)
          (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-render-enable-c dev.gpu.nvgpu::mode dev.gpu.nvgpu::render-if-not-equal))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-render-enable-override)
          (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-render-enable-override dev.gpu.nvgpu::mode dev.gpu.nvgpu::use-render-enable))
(run-pb)
(mxgfx-sync-viewports +ch+ *g*)
(mxgfx-sync-raster +ch+ *g*)
(mxgfx-sync-stream-out +ch+ *g*)
(mxgfx-sync-condition +ch+ *g*)
(chk "vp-swizzle" (and (= (gfx-ref *g* viewport 0 swizzle-x) (gfx-code viewport-swizzle positive-y))
                       (= (gfx-ref *g* viewport 0 swizzle-y) (gfx-code viewport-swizzle positive-x))
                       (= (gfx-ref *g* viewport 0 swizzle-z) (gfx-code viewport-swizzle negative-z))
                       (= (gfx-ref *g* viewport 0 swizzle-w) (gfx-code viewport-swizzle positive-w))))
(chk "conservative" (= (gfx-ref *g* raster conservative) (gfx-code conservative-raster overestimate)))
(chk "stream-out" (and (= (gfx-ref *g* stream-out enable) 1)
                       (= (gfx-ref *g* stream-out-buffer 0 address) #x140000000)
                       (= (gfx-ref *g* stream-out-buffer 0 offset) 64)
                       (= (gfx-ref *g* stream-out-buffer 0 size) 8192)
                       (= (gfx-ref *g* stream-out-buffer 0 stride) 32)))
(chk "condition" (and (= (gfx-ref *g* condition mode) (gfx-code condition-mode not-equal))
                      (= (gfx-ref *g* condition invert) 1)
                      (= (gfx-ref *g* condition address) #x250000000)))

;; Wave 2 2D array texture TIC with base-level=2, 4 layers, and 4x samples
(let ((tw (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
      (sw (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)))
  (setf (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::components) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::components dev.gpu.nvgpu::sizes-a8b8g8r8)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::r-data-type) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::r-data-type dev.gpu.nvgpu::num-unorm)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::g-data-type) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::g-data-type dev.gpu.nvgpu::num-unorm)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::b-data-type) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::b-data-type dev.gpu.nvgpu::num-unorm)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::a-data-type) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::a-data-type dev.gpu.nvgpu::num-unorm)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::x-source) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::x-source dev.gpu.nvgpu::in-r)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::y-source) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::y-source dev.gpu.nvgpu::in-g)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::z-source) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::z-source dev.gpu.nvgpu::in-b)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::w-source) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::w-source dev.gpu.nvgpu::in-a)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::address-bits31to9) (ash #x600000 -9)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::address-bits47to32) 0
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::header-version) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::header-version dev.gpu.nvgpu::select-blocklinear)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::texture-type) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::texture-type dev.gpu.nvgpu::two-d-array)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::width-minus-one) 63
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::height-minus-one) 63
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::depth-minus-one) 3
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::max-mip-level) 5
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::res-view-min-mip-level) 2
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::multi-sample-count) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::multi-sample-count dev.gpu.nvgpu::mode-2x2)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::normalized-coords) 1)
  (dotimes (i 8)
    (gput (+ +tic-pool+ (* 4 32) (* i 4)) (aref tw i))
    (gput (+ +tsc-pool+ (* 4 32) (* i 4)) (aref sw i)))
  (chk "tex-d2-array" (and (= (mxgfx-sync-texture +ch+ *g* 1 (logior 4 (ash 4 20))) 1)
                           (= (gfx-ref *g* texture 1 kind) (gfx-code texture-kind d2-array))
                           (= (gfx-ref *g* texture 1 layers) 4)
                           (= (gfx-ref *g* texture 1 base-level) 2)
                           (= (gfx-ref *g* texture 1 samples) 4)))
  ;; the sRGB switch of an array: R, G and B of A8B8G8R8, R alone of G8R8, nothing of R16 (MX-TIC-SRGB-MASK)
  (let ((keep (aref tw 0)))
    (declare (type (unsigned-byte 32) keep))
    (setf (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::s-r-g-b-conversion) 1)
    (macrolet ((mask (comps) `(progn (setf (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::components)
                                           (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::components ,comps))
                                     (dotimes (i 8) (gput (+ +tic-pool+ (* 4 32) (* i 4)) (aref tw i)))
                                     (mxgfx-sync-texture +ch+ *g* 1 (logior 4 (ash 4 20)))
                                     (gfx-ref *g* texture 1 srgb))))
      (chk "tex-array-srgb" (and (= (mask dev.gpu.nvgpu::sizes-a8b8g8r8) 7) (= (mask dev.gpu.nvgpu::sizes-g8r8) 1)
                                 (= (mask dev.gpu.nvgpu::sizes-r16) 0))))
    (setf (aref tw 0) keep (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::s-r-g-b-conversion) 0))
  ;; Depth-compare on 2D array and cubemap array must yield d2-array-shadow / cube-array-shadow
  (setf (dev.gpu.nvgpu::mxt :tsc sw dev.gpu.nvgpu::depth-compare) 1)
  (dotimes (i 8) (gput (+ +tsc-pool+ (* 4 32) (* i 4)) (aref sw i)))
  (chk "tex-d2-array-shadow" (and (= (mxgfx-sync-texture +ch+ *g* 1 (logior 4 (ash 4 20))) 1)
                                  (= (gfx-ref *g* texture 1 kind) (gfx-code texture-kind d2-array-shadow))
                                  (= (gfx-ref *g* sampler 1 compare-enable) 1)))
  (setf (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::texture-type) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::texture-type dev.gpu.nvgpu::cubemap-array)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::depth-minus-one) 1)
  (dotimes (i 8) (gput (+ +tic-pool+ (* 4 32) (* i 4)) (aref tw i)))
  (chk "tex-cube-array-shadow" (and (= (mxgfx-sync-texture +ch+ *g* 2 (logior 4 (ash 4 20))) 1)
                                    (= (gfx-ref *g* texture 2 kind) (gfx-code texture-kind cube-array-shadow))
                                    (= (gfx-ref *g* texture 2 layers) 12)))
  ;; 10922 cubes are the most that 16 bits of layers count, and one more is refused. What the header says of the levels
  ;; and nothing reads is said once: bit 29 for a last level of its own, 54 for a clamp or a bias
  (flet ((again () (dotimes (i 8) (gput (+ +tic-pool+ (* 4 32) (* i 4)) (aref tw i))) (mxgfx-sync-texture +ch+ *g* 2 (logior 4 (ash 4 20)))))
    (macrolet ((h (f) `(dev.gpu.nvgpu::mxt :tic-bl tw ,(intern (string f) :dev.gpu.nvgpu)))
               (said (bit) `(logbitp ,bit dev.gpu.nvgpu::*mx-said*)))
      (setf (h depth-minus-one) 10921)
      (chk "tex-cube-array-most" (and (= (again) 1) (= (gfx-ref *g* texture 2 layers) 65532)))
      (setf (h depth-minus-one) 10922)
      (chk "tex-cube-array-past" (and (= (again) 0) (= (gfx-ref *g* texture 2 enable) 0)))
      (setf (h depth-minus-one) 1 (h max-mip-level) 2 (h res-view-min-mip-level) 0 (h res-view-max-mip-level) 2 (h min-lod-clamp) 0 (h mip-lod-bias) 0)
      (setq dev.gpu.nvgpu::*mx-said* 0)
      ;; Pre-pollute view-levels to verify mxgfx-tic-populate overwrites stale state on array TICs
      (setf (gfx-ref *g* texture 2 view-levels) 7)
      (chk "tex-view-whole" (and (= (again) 1) (= (gfx-ref *g* texture 2 base-level) 0) (= (gfx-ref *g* texture 2 view-levels) 3) (not (said 29)) (not (said 54))))
      (setf (h res-view-max-mip-level) 1)
      (chk "tex-view-last-level" (and (= (again) 1) (= (gfx-ref *g* texture 2 base-level) 0) (= (gfx-ref *g* texture 2 view-levels) 2) (not (said 29)) (not (said 54))))
      (setf (h res-view-min-mip-level) 1 (h res-view-max-mip-level) 2)
      (chk "tex-view-mip-subrange" (and (= (again) 1) (= (gfx-ref *g* texture 2 base-level) 1) (= (gfx-ref *g* texture 2 view-levels) 2) (not (said 29)) (not (said 54))))
      (let ((saved-ms (h multi-sample-count)))
        (declare (type (unsigned-byte 32) saved-ms))
        (setf (h multi-sample-count) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::multi-sample-count dev.gpu.nvgpu::mode-1x1)
              (h res-view-min-mip-level) 0 (h res-view-max-mip-level) 2)
        (chk "tex-tic-view-whole" (and (= (dev.gpu.nvgpu:mx-tic-texture *g* 2 tw) 1)
                                       (= (gfx-ref *g* texture 2 base-level) 0)
                                       (= (gfx-ref *g* texture 2 view-levels) 3)))
        (setf (h res-view-max-mip-level) 1)
        (chk "tex-tic-view-last-level" (and (= (dev.gpu.nvgpu:mx-tic-texture *g* 2 tw) 1)
                                            (= (gfx-ref *g* texture 2 base-level) 0)
                                            (= (gfx-ref *g* texture 2 view-levels) 2)))
        (setf (h res-view-min-mip-level) 1 (h res-view-max-mip-level) 2)
        (chk "tex-tic-view-subrange" (and (= (dev.gpu.nvgpu:mx-tic-texture *g* 2 tw) 1)
                                          (= (gfx-ref *g* texture 2 base-level) 1)
                                          (= (gfx-ref *g* texture 2 view-levels) 2)))
        (setf (h multi-sample-count) saved-ms))
      (setf (h res-view-min-mip-level) 0 (h mip-lod-bias) 256)
      (chk "tex-view-bias" (and (= (again) 1) (said 54))))))

;; Wave 2 compute dispatch & dispatch-indirect
(mxgfx-dispatch *g* 8 4 2 64 2 1 4096 1 0 0)
(chk "dispatch-direct" (and (= (gfx-ref *g* dispatch kind) (gfx-code dispatch-kind direct))
                            (= (gfx-ref *g* dispatch x) 8)
                            (= (gfx-ref *g* dispatch y) 4)
                            (= (gfx-ref *g* dispatch z) 2)
                            (= (gfx-ref *g* dispatch block-x) 64)
                            (= (gfx-ref *g* dispatch block-y) 2)
                            (= (gfx-ref *g* dispatch shared-memory) 4096)
                            (= (gfx-ref *g* dispatch base-x) 1)))
(mxgfx-dispatch-indirect *g* #x800000 128 32 4 1 2048)
(chk "dispatch-indirect" (and (= (gfx-ref *g* dispatch kind) (gfx-code dispatch-kind indirect))
                              (= (gfx-ref *g* dispatch buffer) #x800000)
                              (= (gfx-ref *g* dispatch offset) 128)
                              (= (gfx-ref *g* dispatch block-x) 32)
                              (= (gfx-ref *g* dispatch shared-memory) 2048)))

;; XFB reload mask & no unrun/undrawn warnings for 0x0E4 and viewport swizzle
(chk "xfb-reload" (and (= dev.gpu.nvgpu::*mx-unrun* 0)
                       (= (dev.gpu.nvgpu::mx-xfb-reload +ch+) 1)
                       (progn (dev.gpu.nvgpu::mx-xfb-clear-reload +ch+ 1)
                              (= (dev.gpu.nvgpu::mx-xfb-reload +ch+) 0))))

;; Viewport z-clip fallback when scale-z = offset-z = 0, and non-trivial swizzle without mx-undrawn
(let ((undrawn-before dev.gpu.nvgpu::*mx-undrawn*))
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-viewport-scale-z 0) 0)
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-viewport-offset-z 0) 0)
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-viewport-clip-min-z 0) (f32-bits 0.25))
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-viewport-clip-max-z 0) (f32-bits 0.75))
  (run-pb)
  (mxgfx-sync-viewports +ch+ *g*)
  (chk "vp-zclip-fallback" (and (= dev.gpu.nvgpu::*mx-undrawn* undrawn-before)
                                (< (abs (- (gfx-ref *g* viewport 0 min-depth) 0.25)) 0.001)
                                (< (abs (- (gfx-ref *g* viewport 0 max-depth) 0.75)) 0.001))))

;; All 5 graphics program stages (VS+prefix, TCS, TES, GS, FS) + patch-points + attribute 18 + per-stage cbufs
(let ((undrawn-before dev.gpu.nvgpu::*mx-undrawn*))
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-patch) 4)
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-pipeline-shader 2) 1)
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-pipeline-program 2) #x3000)
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-pipeline-shader 3) 1)
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-pipeline-program 3) #x4000)
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-pipeline-shader 4) 1)
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-pipeline-program 4) #x5000)
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-vertex-attribute-a 18)
            (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::set-vertex-attribute-a
                          (dev.gpu.nvgpu::stream 0) (dev.gpu.nvgpu::offset 16)
                          (dev.gpu.nvgpu::component-bit-widths dev.gpu.nvgpu::r32-g32-b32-a32)
                          (dev.gpu.nvgpu::numerical-type dev.gpu.nvgpu::num-float)
                          (dev.gpu.nvgpu::source dev.gpu.nvgpu::active)))
  (run-pb)
  (mxgfx-sync-input +ch+ *g* (gfx-code topology patch-list))
  (chk "input-5stages-attr18"
       (and (= dev.gpu.nvgpu::*mx-undrawn* undrawn-before)
            (= (gfx-ref *g* primitive patch-points) 4)
            (= (gfx-ref *g* program (gfx-code shade-stage tess-control) identity) #x103000)
            (= (gfx-ref *g* program (gfx-code shade-stage tess-eval) identity) #x104000)
            (= (gfx-ref *g* program (gfx-code shade-stage geometry) identity) #x105000)
            (= (gfx-ref *g* vertex-attribute 18 enable) 1)
            (= (gfx-ref *g* vertex-attribute 18 offset) 16)))
  (dev.gpu.nvgpu::mx-derive-input +ch+ *g* (gfx-code topology point-list))
  (chk "derive-input-gs-on"
       (= (gfx-ref *g* program (gfx-code shade-stage geometry) identity) #x105000))
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-pipeline-shader 4) 0)
  (run-pb)
  (dev.gpu.nvgpu::mx-derive-input +ch+ *g* (gfx-code topology point-list))
  (chk "derive-input-gs-off"
       (= (gfx-ref *g* program (gfx-code shade-stage geometry) identity) 0)))

;; Per-stage cbuf lookup for tess-control (group 1), tess-eval (group 2), geometry (group 3)
(gput (+ +cb-vs+ #x400) #x11111111)
(gput (+ +cb-vs+ #x500) #x22222222)
(gput (+ +cb-vs+ #x600) #x33333333)
(setf (gfx-ref *g* constant-buffer (+ (* 1 18) 0) address) (+ +cb-vs+ #x400)
      (gfx-ref *g* constant-buffer (+ (* 1 18) 0) size) 256
      (gfx-ref *g* constant-buffer (+ (* 2 18) 0) address) (+ +cb-vs+ #x500)
      (gfx-ref *g* constant-buffer (+ (* 2 18) 0) size) 256
      (gfx-ref *g* constant-buffer (+ (* 3 18) 0) address) (+ +cb-vs+ #x600)
      (gfx-ref *g* constant-buffer (+ (* 3 18) 0) size) 256)
(chk "cbuf-tcs-tes-gs" (and (= (mxgfx-cbuf-word *g* (gfx-code shade-stage tess-control) 0 0) #x11111111)
                            (= (mxgfx-cbuf-word *g* (gfx-code shade-stage tess-eval) 0 0) #x22222222)
                            (= (mxgfx-cbuf-word *g* (gfx-code shade-stage geometry) 0 0) #x33333333)))
;; Raw UINT format mapping for SULD.D.32 (4/8/16B uncompressed color -> R32/R32G32/R32G32B32A32_UINT; depth/BC -> 0)
(let* ((t-u (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::r-data-type dev.gpu.nvgpu::num-uint))
       (t-n (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::r-data-type dev.gpu.nvgpu::num-unorm))
       (t-f (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::r-data-type dev.gpu.nvgpu::num-float))
       (u32 (dev.gpu.nvgpu:mx-texture-texfmt (logior (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::components dev.gpu.nvgpu::sizes-r32) (ash t-u 7))))
       (u64 (dev.gpu.nvgpu:mx-texture-texfmt (logior (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::components dev.gpu.nvgpu::sizes-r32-g32) (ash t-u 7))))
       (u128 (dev.gpu.nvgpu:mx-texture-texfmt (logior (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::components dev.gpu.nvgpu::sizes-r32-g32-b32-a32) (ash t-u 7))))
       (rgba8 (dev.gpu.nvgpu:mx-texture-texfmt (logior (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::components dev.gpu.nvgpu::sizes-a8b8g8r8) (ash t-n 7))))
       (rg32f (dev.gpu.nvgpu:mx-texture-texfmt (logior (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::components dev.gpu.nvgpu::sizes-r32-g32) (ash t-f 7))))
       (rgba32f (dev.gpu.nvgpu:mx-texture-texfmt (logior (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::components dev.gpu.nvgpu::sizes-r32-g32-b32-a32) (ash t-f 7))))
       (bc1 (dev.gpu.nvgpu:mx-texture-texfmt (logior (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::components dev.gpu.nvgpu::sizes-dxt1) (ash t-n 7))))
       (z24s8 (dev.gpu.nvgpu:mx-texture-texfmt (logior (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::components dev.gpu.nvgpu::sizes-s8z24) (ash t-n 7)))))
  (chk "raw-uint-texfmt"
       (and (/= u32 0) (/= u64 0) (/= u128 0)
            (= (dev.gpu.nvgpu:mxgfx-raw-uint-texfmt rgba8) u32)
            (= (dev.gpu.nvgpu:mxgfx-raw-uint-texfmt rg32f) u64)
            (= (dev.gpu.nvgpu:mxgfx-raw-uint-texfmt rgba32f) u128)
            (= (dev.gpu.nvgpu:mxgfx-raw-uint-texfmt bc1) 0)
            (= (dev.gpu.nvgpu:mxgfx-raw-uint-texfmt z24s8) 0))))

;; 2D MSAA (non-array) TIC in mxgfx-sync-texture without *mx-tic-refused*
(let ((tw (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
      (sw (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
      (ref-before dev.gpu.nvgpu::*mx-tex-refused*))
  (setf (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::components) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::components dev.gpu.nvgpu::sizes-a8b8g8r8)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::r-data-type) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::r-data-type dev.gpu.nvgpu::num-unorm)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::g-data-type) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::g-data-type dev.gpu.nvgpu::num-unorm)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::b-data-type) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::b-data-type dev.gpu.nvgpu::num-unorm)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::a-data-type) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::a-data-type dev.gpu.nvgpu::num-unorm)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::x-source) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::x-source dev.gpu.nvgpu::in-r)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::y-source) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::y-source dev.gpu.nvgpu::in-g)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::z-source) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::z-source dev.gpu.nvgpu::in-b)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::w-source) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::w-source dev.gpu.nvgpu::in-a)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::address-bits31to9) (ash #x700000 -9)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::header-version) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::header-version dev.gpu.nvgpu::select-blocklinear)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::texture-type) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::texture-type dev.gpu.nvgpu::two-d)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::width-minus-one) 31
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::height-minus-one) 31
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::multi-sample-count) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::multi-sample-count dev.gpu.nvgpu::mode-2x2)
        (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::normalized-coords) 1)
  (dotimes (i 8)
    (gput (+ +tic-pool+ (* 5 32) (* i 4)) (aref tw i))
    (gput (+ +tsc-pool+ (* 5 32) (* i 4)) (aref sw i)))
  (chk "tex-2d-msaa" (and (= (mxgfx-sync-texture +ch+ *g* 3 (logior 5 (ash 5 20))) 1)
                          (= dev.gpu.nvgpu::*mx-tex-refused* ref-before)
                          (= (gfx-ref *g* texture 3 kind) (gfx-code texture-kind d2))
                          (= (gfx-ref *g* texture 3 samples) 4)))
  ;; BORDER_SIZE 0..3 is a border of 1 to 8 texels in the image; 7 takes the sampler's colour
  (chk "tex-border-texels" (= (gfx-ref *g* texture 3 border) 1))
  (setf (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::border-size)
        (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::border-size dev.gpu.nvgpu::border-sampler-color))
  (dotimes (i 8) (gput (+ +tic-pool+ (* 5 32) (* i 4)) (aref tw i)))
  (chk "tex-border-sampler-colour" (and (= (mxgfx-sync-texture +ch+ *g* 3 (logior 5 (ash 5 20))) 1)
                                        (= (gfx-ref *g* texture 3 border) 0))))

;;; ---- 9. Regression tests for #1999: 40-bit VA bounds, reset defaults, pushbuffer header, NaN ----

(chk "va-bounds-helpers"
     (and (= +mxgfx-va-limit+ #x10000000000)
          (= (mxgfx-valid-va-p 0) 0)
          (= (mxgfx-valid-va-p #x1000) 1)
          (= (mxgfx-valid-va-p #xFFFFFFFFFF) 1)
          (= (mxgfx-valid-va-p #x10000000000) 0)
          (= (mxgfx-clamp-span 0 64) 0)
          (= (mxgfx-clamp-span #x10000000000 64) 0)
          (= (mxgfx-clamp-span #xFFFFFFFFF0 64) 16)
          (= (mxgfx-clamp-span #x2000 64) 64)))

(let ((h0 (mxgfx-decode-pb-header #x0001FFF0))
      (h1 (mxgfx-decode-pb-header (dev.gpu.nvgpu:pb-header dev.gpu.nvgpu:+pb-increasing+ 2 #x123 4)))
      (h4 (mxgfx-decode-pb-header (dev.gpu.nvgpu:pb-header dev.gpu.nvgpu:+pb-inline+ 1 #x45 7))))
  (chk "pb-header-decode"
       (and (= (ldb (byte 3 32) h0) 0)
            (logbitp 62 h0)
            (not (logbitp 63 h0))
            (= (ldb (byte 13 16) h0) 0)
            (= (ldb (byte 3 12) h0) 7)
            (= (ldb (byte 12 0) h0) #xFF0)
            (logbitp 63 h1)
            (not (logbitp 62 h1))
            (= (ldb (byte 13 16) h1) 4)
            (= (ldb (byte 3 12) h1) 2)
            (= (ldb (byte 12 0) h1) #x123)
            (logbitp 63 h4)
            (logbitp 61 h4)
            (= (ldb (byte 13 16) h4) 0))))

;; Default SET_ALPHA_FUNC (0x0000) when alpha-test disabled is normalized to OGL_ALWAYS without odd-value warning;
;; explicit enabled alpha-test with 0x0000 preserves the diagnostic path.
(let ((odd-before dev.gpu.nvgpu::*mx-odd-values*)
      (m-af (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-alpha-func))
      (m-df (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-depth-func))
      (m-at (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-alpha-test)))
  (setf (dev.gpu.nvgpu::mx-r3d +ch+ m-af) 0
        (dev.gpu.nvgpu::mx-r3d +ch+ m-at) 0)
  (mxgfx-sync-tests +ch+ *g*)
  (chk "alpha-func-reset-default"
       (and (= dev.gpu.nvgpu::*mx-odd-values* odd-before)
            (= (dev.gpu.nvgpu::mx-r3d +ch+ m-af) #x0207)
            (= (gfx-ref *g* alpha-test compare) (gfx-code compare-op always))))
  (setf (dev.gpu.nvgpu::mx-r3d +ch+ m-af) 0
        (dev.gpu.nvgpu::mx-r3d +ch+ m-df) 0)
  (mxgfx-reset-defaults +ch+)
  (chk "mxgfx-reset-defaults"
       (and (= (dev.gpu.nvgpu::mx-r3d +ch+ m-af) #x0207)
            (= (dev.gpu.nvgpu::mx-r3d +ch+ m-df) #x0207)))
  (setf (dev.gpu.nvgpu::mx-r3d +ch+ m-af) 0
        (dev.gpu.nvgpu::mx-r3d +ch+ m-at) 1)
  (mxgfx-sync-tests +ch+ *g*)
  (chk "alpha-func-enabled-zero-warns"
       (and (= (dev.gpu.nvgpu::mx-r3d +ch+ m-af) 0)
            (= dev.gpu.nvgpu::*mx-odd-values* (+ odd-before 1)))))

;; Out-of-bounds (>= 0x10000000000) GMMU VAs are rejected/cleared across targets, vertex streams, TIC pools, cbufs, and indirect ops.
(let ((g2 (make-gfx)))
  (setf (dev.gpu.nvgpu::mx-r3d +ch+ (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-color-target-a 2)) #x100
        (dev.gpu.nvgpu::mx-r3d +ch+ (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-color-target-b 2)) 0
        (dev.gpu.nvgpu::mx-r3d +ch+ (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-color-target-width 2)) 64
        (dev.gpu.nvgpu::mx-r3d +ch+ (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-color-target-height 2)) 64
        (dev.gpu.nvgpu::mx-r3d +ch+ (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-color-target-format 2))
        (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-color-target-format dev.gpu.nvgpu::v dev.gpu.nvgpu::a8b8g8r8))
  (mxgfx-sync-targets +ch+ g2)
  (chk "target-va-40bit-guard" (= (gfx-ref g2 attachment 2 address) 0))

  (setf (dev.gpu.nvgpu::mx-r3d +ch+ (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-vertex-stream-a-format 4))
        (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::set-vertex-stream-a-format (dev.gpu.nvgpu::enable 1) (dev.gpu.nvgpu::stride 16))
        (dev.gpu.nvgpu::mx-r3d +ch+ (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-vertex-stream-a-location-a 4)) #x100
        (dev.gpu.nvgpu::mx-r3d +ch+ (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-vertex-stream-a-location-b 4)) 0)
  (mxgfx-sync-input +ch+ g2 (gfx-code topology triangle-list))
  (chk "vtx-stream-va-40bit-guard"
       (and (= (gfx-ref g2 vertex-buffer 4 address) 0)
            (= (gfx-ref g2 vertex-buffer 4 size) 0)))

  ;; TIC with address-bits47to32 = #x100 (#x10000000000) must be refused and zero texture address/dims.
  (let ((tw (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)))
    (setf (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::components) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::components dev.gpu.nvgpu::sizes-a8b8g8r8)
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::r-data-type) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::r-data-type dev.gpu.nvgpu::num-unorm)
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::g-data-type) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::g-data-type dev.gpu.nvgpu::num-unorm)
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::b-data-type) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::b-data-type dev.gpu.nvgpu::num-unorm)
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::a-data-type) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::a-data-type dev.gpu.nvgpu::num-unorm)
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::x-source) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::x-source dev.gpu.nvgpu::in-r)
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::y-source) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::y-source dev.gpu.nvgpu::in-g)
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::z-source) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::z-source dev.gpu.nvgpu::in-b)
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::w-source) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::w-source dev.gpu.nvgpu::in-a)
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::header-version) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::header-version dev.gpu.nvgpu::select-blocklinear)
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::texture-type) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::texture-type dev.gpu.nvgpu::two-d)
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::address-bits47to32) #x100
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::width-minus-one) 15
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::height-minus-one) 15)
    (dotimes (i 8)
      (gput (+ +tic-pool+ (* 6 32) (* i 4)) (aref tw i)))
    (setf (gfx-ref g2 texture 4 address) #xDEAD
          (gfx-ref g2 texture 4 width) 99)
    (chk "tic-va-40bit-guard"
         (and (= (mxgfx-sync-texture +ch+ g2 4 (logior 6 (ash 5 20))) 0)
              (= (gfx-ref g2 texture 4 address) 0)
              (= (gfx-ref g2 texture 4 width) 0))))

  ;; OOB TIC pool VA (#x10000000000) refused before pool read.
  (let ((save-a (dev.gpu.nvgpu::mx-r3d +ch+ (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-tex-header-pool-a)))
        (save-b (dev.gpu.nvgpu::mx-r3d +ch+ (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-tex-header-pool-b))))
    (setf (dev.gpu.nvgpu::mx-r3d +ch+ (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-tex-header-pool-a)) #x100
          (dev.gpu.nvgpu::mx-r3d +ch+ (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-tex-header-pool-b)) 0)
    (chk "tic-pool-va-40bit-guard" (and (= (mxgfx-sync-texture +ch+ g2 4 0) 1)
                                        (= (gfx-ref g2 texture 4 address) 0)
                                        (= (gfx-ref g2 texture 4 width) 1)))
    (setf (dev.gpu.nvgpu::mx-r3d +ch+ (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-tex-header-pool-a)) save-a
          (dev.gpu.nvgpu::mx-r3d +ch+ (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-tex-header-pool-b)) save-b))

  ;; Cbuf OOB word-off & OOB VA + NaN clamp + indirect VA guards.
  (setf (dev.gpu.nvgpu::mx-r3d +ch+ (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-render-enable-c)) 1
        (gfx-ref g2 constant-buffer 0 address) #x10000000000
        (gfx-ref g2 constant-buffer 0 size) 256)
  (chk "cbuf-and-nan-and-indirect-guards"
       (and (= (mxgfx-cbuf-word g2 (gfx-code shade-stage vertex) 0 0) 0)
            (= (mxgfx-cbuf-word *g* (gfx-code shade-stage vertex) 0 #x4000) 0)
            (= (mxgfx-clamp01 (bits-f32 #x7FC00000)) 0.0)
            (= (mxgfx-draw-indirect +ch+ g2 0 0 #x10000000000 0 1 16) 0)
            (progn
              (setf (gfx-ref g2 dispatch buffer) 0)
              (mxgfx-dispatch-indirect g2 #x10000000000 0 1 1 1 0)
              (= (gfx-ref g2 dispatch buffer) 0))))
  (setf (gfx-ref g2 viewport count) 1
        (gfx-ref g2 viewport 0 width) 64.0
        (gfx-ref g2 viewport 0 height) 64.0
        (gfx-ref g2 viewport 0 min-depth) -0.5
        (gfx-ref g2 viewport 0 max-depth) 2.0)
  (mxgfx-normalize-viewports g2)
  (chk "s8z24-viewport-clamp-u64-overflow-guards"
       (and (= (mxgfx-texfmt-num-kind (dev.gpu.nvgpu::mx-zeta-texfmt (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-zt-format dev.gpu.nvgpu::v dev.gpu.nvgpu::z24s8))) 0)
            (= (mxgfx-texfmt-num-kind (dev.gpu.nvgpu::mx-zeta-texfmt (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-zt-format dev.gpu.nvgpu::v dev.gpu.nvgpu::s8z24))) 0)
            (= (gfx-ref g2 viewport 0 min-depth) 0.0)
            (= (gfx-ref g2 viewport 0 max-depth) 1.0)
            (= (mxgfx-draw-indirect +ch+ g2 0 0 #x1000 #xFFFFFFFFFFFFF000 1 16) 0)
            (progn
              (setf (gfx-ref g2 dispatch buffer) 0)
              (mxgfx-dispatch-indirect g2 #x1000 #xFFFFFFFFFFFFF000 1 1 1 0)
              (= (gfx-ref g2 dispatch buffer) 0))))

  ;; Wave 5: clamp-rect, init-overlay-gfx, nv-color decode, stage cbuf groups, TIC mip clamp, clear early-out, linear span
  (multiple-value-bind (cx cy cw ch-px) (mxgfx-clamp-rect -4 8 40 120 64 64)
    (multiple-value-bind (ox oy ow oh) (mxgfx-clamp-rect 70 80 16 16 64 64)
      (multiple-value-bind (hx hy hw hh) (mxgfx-clamp-rect 8 12 #xFFFFFFFF #xFFFFFFFF 64 64)
        (chk "wave5-clamp-rect"
             (and (= cx 0) (= cy 8) (= cw 36) (= ch-px 56)
                  (= ox 64) (= oy 64) (= ow 0) (= oh 0)
                  (= hx 8) (= hy 12) (= hw 56) (= hh 52))))))

  (let ((ov (make-gfx)))
    (setf (gfx-ref g2 vertex-attribute 3 enable) 1
          (gfx-ref g2 depth test) 1)
    (mxgfx-init-overlay-gfx ov g2 128 96 #xD5 #xABC #x111 #x222)
    (chk "wave5-init-overlay-gfx"
         (and (= (gfx-ref ov color-target count) 1)
              (= (gfx-ref ov color-target 0 format) #xD5)
              (= (gfx-ref ov attachment 0 view) #xABC)
              (= (gfx-ref ov program 0 identity) #x111)
              (= (gfx-ref ov program 1 identity) #x222)
              (= (gfx-ref ov vertex-attribute 3 enable) 0)
              (= (gfx-ref ov depth test) 0)
              (= (gfx-ref ov viewport 0 width) 128.0)
              (= (gfx-ref ov viewport 0 height) 96.0))))

  (chk "wave5-nv-color-decode"
       (and (= (mxgfx-nv-color-bpp 1) 4)
            (= (mxgfx-nv-color-bpp 4) 2)
            (= (mxgfx-nv-color-bpp 6) 2)
            (= (mxgfx-nv-color-bpp 7) 2)
            (= (mxgfx-nv-color-bpp 3) 0)
            (= (mxgfx-decode-nv-pixel 1 #x12345678) #x12345678)
            (= (mxgfx-decode-nv-pixel 2 #x00112233) #xFF112233)
            (= (mxgfx-decode-nv-pixel 4 #xF800) #xFF0000FF)
            (= (mxgfx-decode-nv-pixel 5 #x11223344) #x11443322)
            (= (mxgfx-decode-nv-pixel 6 #xF801) #xFF0000FF)
            (= (mxgfx-decode-nv-pixel 7 #xF00F) #xFF0000FF)
            (= (mxgfx-decode-nv-pixel 3 #x11223344) 0)))

  (gput #x4100 #xCAFEBABE)
  (gput #x4104 #xBEEF1234)
  (gput #x4108 #x00112233)
  (setf (gfx-ref g2 constant-buffer (+ (* 1 18) 2) address) #x4100
        (gfx-ref g2 constant-buffer (+ (* 1 18) 2) size) 64
        (gfx-ref g2 constant-buffer (+ (* 2 18) 2) address) #x4104
        (gfx-ref g2 constant-buffer (+ (* 2 18) 2) size) 64
        (gfx-ref g2 constant-buffer (+ (* 3 18) 2) address) #x4108
        (gfx-ref g2 constant-buffer (+ (* 3 18) 2) size) 64)
  (chk "wave5-stage-cbuf-groups"
       (and (= (mxgfx-stage-cbuf-group (gfx-code shade-stage vertex)) 0)
            (= (mxgfx-stage-cbuf-group (gfx-code shade-stage tess-control)) 1)
            (= (mxgfx-stage-cbuf-group (gfx-code shade-stage tess-eval)) 2)
            (= (mxgfx-stage-cbuf-group (gfx-code shade-stage geometry)) 3)
            (= (mxgfx-stage-cbuf-group (gfx-code shade-stage fragment)) 4)
            (= (mxgfx-cbuf-word g2 (gfx-code shade-stage tess-control) 2 0) #xCAFEBABE)
            (= (mxgfx-cbuf-word g2 (gfx-code shade-stage tess-eval) 2 0) #xBEEF1234)
            (= (mxgfx-cbuf-word g2 (gfx-code shade-stage geometry) 2 0) #x00112233)))

  (let ((tw (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)))
    (setf (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::components) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::components dev.gpu.nvgpu::sizes-a8b8g8r8)
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::r-data-type) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::r-data-type dev.gpu.nvgpu::num-unorm)
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::g-data-type) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::g-data-type dev.gpu.nvgpu::num-unorm)
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::b-data-type) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::b-data-type dev.gpu.nvgpu::num-unorm)
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::a-data-type) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::a-data-type dev.gpu.nvgpu::num-unorm)
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::x-source) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::x-source dev.gpu.nvgpu::in-r)
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::y-source) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::y-source dev.gpu.nvgpu::in-g)
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::z-source) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::z-source dev.gpu.nvgpu::in-b)
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::w-source) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::w-source dev.gpu.nvgpu::in-a)
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::header-version) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::header-version dev.gpu.nvgpu::select-blocklinear)
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::texture-type) (dev.gpu.nvgpu::mxtv :tic-bl dev.gpu.nvgpu::texture-type dev.gpu.nvgpu::two-d-array)
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::address-bits31to9) (ash #x5000 -9)
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::width-minus-one) 15
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::height-minus-one) 15
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::depth-minus-one) 1
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::max-mip-level) 12
          (dev.gpu.nvgpu::mxt :tic-bl tw dev.gpu.nvgpu::res-view-min-mip-level) 9)
    (dotimes (i 8) (gput (+ +tic-pool+ (* 7 32) (* i 4)) (aref tw i)))
    (chk "wave5-tic-mip-clamp"
         (and (= (mxgfx-sync-texture +ch+ g2 5 (logior 7 (ash 5 20))) 1)
              (= (gfx-ref g2 texture 5 levels) 5)
              (= (gfx-ref g2 texture 5 base-level) 4))))

  (let ((save-ctl (dev.gpu.nvgpu::mx-r3d +ch+ (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-clear-surface-control)))
        (save-sm (dev.gpu.nvgpu::mx-r3d +ch+ (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-stencil-mask))))
    (setf (dev.gpu.nvgpu::mx-r3d +ch+ (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-clear-surface-control))
          (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::set-clear-surface-control (dev.gpu.nvgpu::respect-stencil-mask 1))
          (dev.gpu.nvgpu::mx-r3d +ch+ (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-stencil-mask)) 0)
    (setf (gfx-ref g2 clear layer) #xAA)
    (chk "wave5-clear-surface-early-out"
         (and (= (mxgfx-clear-surface +ch+ g2 (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::clear-surface (dev.gpu.nvgpu::stencil-enable 1))) 0)
              (= (gfx-ref g2 clear layer) #xAA)))
    (setf (dev.gpu.nvgpu::mx-r3d +ch+ (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-clear-surface-control)) save-ctl
          (dev.gpu.nvgpu::mx-r3d +ch+ (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-stencil-mask)) save-sm))

  (chk "wave5-target-span-linear-u64"
       (and (= (mxgfx-target-span 16 4 8 (gfx-code texture-layout linear) 0 4) 256)
            (= (mxgfx-target-span 65536 65536 0 (gfx-code texture-layout linear) 0 4) #x400000000)))

  ;; Wave 7: bound RT types, depth/stencil repack & writeback info, depth swizzle, mip geom
  (let ((bg (make-gfx)))
    (setf (gfx-ref bg color-target count) 2
          (gfx-ref bg color-target 0 format) (dev.gpu.nvgpu::mx-color-texfmt (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-color-target-format dev.gpu.nvgpu::v dev.gpu.nvgpu::ru32))
          (gfx-ref bg attachment 0 address) #x10000
          (gfx-ref bg color-target 1 format) (dev.gpu.nvgpu::mx-color-texfmt (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-color-target-format dev.gpu.nvgpu::v dev.gpu.nvgpu::rs32))
          (gfx-ref bg attachment 1 address) 0)
    (chk "wave7-bound-rt-types"
         (and (= (mxgfx-bound-rt-types bg) 1)
              (= (mxgfx-rt-types bg) 9))))
  (let ((z24s8 (dev.gpu.nvgpu::mx-zeta-texfmt (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-zt-format dev.gpu.nvgpu::v dev.gpu.nvgpu::z24s8)))
        (z16 (dev.gpu.nvgpu::mx-zeta-texfmt (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-zt-format dev.gpu.nvgpu::v dev.gpu.nvgpu::z16)))
        (zf32s8 (dev.gpu.nvgpu::mx-zeta-texfmt (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-zt-format dev.gpu.nvgpu::v dev.gpu.nvgpu::zf32-x24s8))))
    (multiple-value-bind (zc db sb) (mxgfx-depth-wb-info z24s8)
      (chk "wave7-depth-wb-info"
           (and (= zc #x14) (= db 4) (= sb 1)
                (= (mxgfx-depth-bpp z16) 2)
                (= (mxgfx-depth-bpp zf32s8) 8)))))
  (chk "wave7-ds-repack-and-swizzle"
       (and (mxgfx-ds-repack-p #x29)
            (not (mxgfx-ds-repack-p #x2F))
            (= (mxgfx-ds-repack-bits #x29 #x123456AB) #x123456)
            (= (mxgfx-ds-repack-bits #x2B #xAB123456) #x123456)
            (= (mxgfx-depth-swizzle-component (gfx-code component-swizzle g) (gfx-code component-swizzle g) t)
               (gfx-code component-swizzle g))
            (= (mxgfx-depth-swizzle-component (gfx-code component-swizzle r) (gfx-code component-swizzle g) t)
               (gfx-code component-swizzle zero))
            (= (mxgfx-depth-swizzle-component (gfx-code component-swizzle g) (gfx-code component-swizzle g) nil)
               (gfx-code component-swizzle r))))
  (multiple-value-bind (lw lh ld lwb lrows) (mxgfx-tex-level-geom #x08 32 16 4 1)
    (chk "wave7-tex-level-geom"
         (and (= lw 16) (= lh 8) (= ld 2) (= lwb 64) (= lrows 8))))

  ;; Wave 8: stage unit range, prog key, part words, texture metadata keys, batch cap, index stage info
  (multiple-value-bind (vb vc) (mxgfx-stage-unit-range (gfx-code shade-stage vertex))
    (multiple-value-bind (fb fc) (mxgfx-stage-unit-range (gfx-code shade-stage fragment))
      (chk "wave8-stage-unit-range"
           (and (= vb 28) (= vc 4) (= fb 0) (= fc 28)))))
  (chk "wave8-prog-and-tex-keys"
       (and (/= (mxgfx-prog-key (gfx-code shade-stage vertex) #x1234 (ash #x5A 56))
                (mxgfx-prog-key (gfx-code shade-stage vertex) #x1234 0))
            (/= (mxgfx-prog-key (gfx-code shade-stage fragment) #x1234 #xABCD)
                (mxgfx-prog-key (gfx-code shade-stage fragment) #x1234 0))
            (= (mxgfx-part-words 2 9) 36)
            (= (mxgfx-pack-unit-word #x12 3 2) #x02030012)
            (= (mxgfx-tex-dim-kind nil nil) 0)
            (= (mxgfx-tex-dim-kind t nil) 2)
            (= (mxgfx-tex-dim-kind nil t) 4)
            (= (mxgfx-tex-view-type nil nil t) 4)
            (= (mxgfx-tex-cache-key #x21 6 1 t) (logior #x21 (ash 6 8) (ash 1 24) (ash 1 25)))
            (= (mxgfx-batch-cap 65536 32768 4096 8192) 4)))
  (let ((ig (make-gfx)))
    (setf (gfx-ref ig index address) #x10000
          (gfx-ref ig index type) (gfx-code index-type uint8)
          (gfx-ref ig draw count) 12
          (gfx-ref ig draw first) 3)
    (multiple-value-bind (ok itype icnt iaddr u8-p bytes) (mxgfx-index-stage-info ig)
      (chk "wave8-index-stage-info"
           (and ok (= itype (gfx-code index-type uint8))
                (= icnt 12) (= iaddr #x10003) u8-p (= bytes 24)))))

  ;; Wave 9: surface row bytes, texture layers/dim compatibility, sampler key/clamp, clear rect info
  (chk "wave9-surface-row-bytes-and-layers"
       (and (= (mxgfx-surface-row-bytes 16 32 1 4) 64)
            (= (mxgfx-surface-row-bytes 16 128 0 4) 128)
            (= (mxgfx-tex-layers nil t 4) 6)
            (= (mxgfx-tex-layers nil nil 5) 5)
            (= (mxgfx-tex-layers t nil 4) 1)
            (mxgfx-unit-dim-ok-p nil nil t (gfx-code shade-dim dim-2d))
            (not (mxgfx-unit-dim-ok-p nil t t (gfx-code shade-dim dim-2d)))
            (mxgfx-unit-dim-ok-p t nil nil (gfx-code shade-dim dim-3d))
            (mxgfx-unit-dim-ok-p nil t nil (gfx-code shade-dim dim-cube))))
  (let ((sg (make-gfx))
        (tsc (make-array 8 :element-type '(unsigned-byte 32) :initial-contents '(1 2 3 4 5 6 7 8))))
    (setf (gfx-ref sg sampler 0 compare-enable) 1
          (gfx-ref sg sampler 0 min-filter) (gfx-code filter linear)
          (gfx-ref sg sampler 0 mag-filter) (gfx-code filter linear)
          (gfx-ref sg sampler 0 mipmap-mode) (gfx-code mipmap-mode linear)
          (gfx-ref sg sampler 0 anisotropy) 4.0)
    (let ((k1 (mxgfx-tsc-sampler-key 1 0 tsc))
          (k2 (mxgfx-tsc-sampler-key 1 1 tsc))
          (clamped nil))
      (mxgfx-with-clamped-sampler sg 0 1 1
        (setq clamped (and (= (gfx-ref sg sampler 0 compare-enable) 0)
                           (= (gfx-ref sg sampler 0 min-filter) (gfx-code filter nearest))
                           (= (gfx-ref sg sampler 0 anisotropy) 1.0))))
      (chk "wave9-sampler-key-and-clamp"
           (and (/= k1 0) (/= k1 k2) clamped
                (= (gfx-ref sg sampler 0 compare-enable) 1)
                (= (gfx-ref sg sampler 0 min-filter) (gfx-code filter linear))
                (= (gfx-ref sg sampler 0 anisotropy) 4.0)))))
  (let ((cg (make-gfx)))
    (setf (gfx-ref cg pass width) 64
          (gfx-ref cg pass height) 48
          (gfx-ref cg clear write-mask) #x5
          (gfx-ref cg clear aspects) 7
          (gfx-ref cg clear stencil-mask) 0
          (gfx-ref cg clear x) -4
          (gfx-ref cg clear y) 8
          (gfx-ref cg clear width) 80
          (gfx-ref cg clear height) 60)
    (multiple-value-bind (x0 y0 cw ch pw ph cmask aspects) (mxgfx-clear-rect-info cg)
      (chk "wave9-clear-rect-info"
           (and (= x0 0) (= y0 8) (= cw 64) (= ch 40)
                (= pw 64) (= ph 48) (= cmask 5) (= aspects 3))))))

  ;; Slice 4 cross-backend parity guards (silent so golden output stays unchanged):
  ;; Gap 1: mxgfx-unit-dim-ok-p (cube<->cube-array, 3d-array, 2d<->2d-array view compat vs vk/dx12)
  (flet ((ref-dim-ok (d3 is-cube is-array dim arrayed)
           (declare (ignore arrayed))
           (and (not (and is-array d3))
                (eq (not d3) (not (= dim (gfx-code shade-dim dim-3d))))
                (eq (not is-cube) (not (= dim (gfx-code shade-dim dim-cube)))))))
    (dolist (shape '((nil nil nil) (nil nil t) (t nil nil) (nil t nil) (nil t t) (t nil t)))
      (let ((d3 (nth 0 shape)) (is-cube (nth 1 shape)) (is-array (nth 2 shape)))
        (dolist (dim (list (gfx-code shade-dim dim-1d) (gfx-code shade-dim dim-2d)
                           (gfx-code shade-dim dim-3d) (gfx-code shade-dim dim-cube)))
          (dolist (arrayed '(nil t))
            (let ((got (mxgfx-unit-dim-ok-p d3 is-cube is-array dim arrayed))
                  (want (ref-dim-ok d3 is-cube is-array dim arrayed)))
              (unless (eq (not got) (not want))
                (error "gap1 parity mismatch: shape=~S dim=~D arrayed=~S got=~S want=~S"
                       shape dim arrayed got want)))))))
    (unless (and (mxgfx-unit-dim-ok-p nil t t (gfx-code shade-dim dim-cube) t)
                 (mxgfx-unit-dim-ok-p nil t t (gfx-code shade-dim dim-cube))
                 (mxgfx-unit-dim-ok-p nil t t (gfx-code shade-dim dim-cube) nil)
                 (mxgfx-unit-dim-ok-p nil t nil (gfx-code shade-dim dim-cube) t)
                 (not (mxgfx-unit-dim-ok-p t nil t (gfx-code shade-dim dim-3d) t))
                 (mxgfx-unit-dim-ok-p nil nil nil (gfx-code shade-dim dim-2d) t)
                 (mxgfx-unit-dim-ok-p nil nil t (gfx-code shade-dim dim-2d) nil))
      (error "gap1 cube-array / 3d-array / 2d-array compat explicit check failed")))

  ;; Gap 2: mxgfx-with-clamped-sampler (shadow compare-enable, mipmap-mode none, clamp-to-border -> clamp-to-edge)
  (let ((sg (make-gfx)))
    (setf (gfx-ref sg sampler 0 compare-enable) 1
          (gfx-ref sg sampler 0 min-filter) (gfx-code filter linear)
          (gfx-ref sg sampler 0 mag-filter) (gfx-code filter linear)
          (gfx-ref sg sampler 0 mipmap-mode) (gfx-code mipmap-mode none)
          (gfx-ref sg sampler 0 anisotropy) 8.0
          (gfx-ref sg sampler 0 address-u) (gfx-code address-mode clamp-to-border)
          (gfx-ref sg sampler 0 address-v) (gfx-code address-mode repeat)
          (gfx-ref sg sampler 0 address-w) (gfx-code address-mode clamp-to-border))
    (mxgfx-with-clamped-sampler sg 0 1 0
      (unless (and (= (gfx-ref sg sampler 0 compare-enable) 1)
                   (= (gfx-ref sg sampler 0 min-filter) (gfx-code filter linear))
                   (= (gfx-ref sg sampler 0 mag-filter) (gfx-code filter linear))
                   (= (gfx-ref sg sampler 0 mipmap-mode) (gfx-code mipmap-mode none))
                   (= (gfx-ref sg sampler 0 anisotropy) 8.0)
                   (= (gfx-ref sg sampler 0 address-u) (gfx-code address-mode clamp-to-border))
                   (= (gfx-ref sg sampler 0 address-v) (gfx-code address-mode repeat))
                   (= (gfx-ref sg sampler 0 address-w) (gfx-code address-mode clamp-to-border)))
        (error "gap2 float shadow sampler unexpectedly clamped")))
    (mxgfx-with-clamped-sampler sg 0 1 1
      (unless (and (= (gfx-ref sg sampler 0 compare-enable) 0)
                   (= (gfx-ref sg sampler 0 min-filter) (gfx-code filter nearest))
                   (= (gfx-ref sg sampler 0 mag-filter) (gfx-code filter nearest))
                   (= (gfx-ref sg sampler 0 mipmap-mode) (gfx-code mipmap-mode none))
                   (= (gfx-ref sg sampler 0 anisotropy) 1.0)
                   (= (gfx-ref sg sampler 0 address-u) (gfx-code address-mode clamp-to-edge))
                   (= (gfx-ref sg sampler 0 address-v) (gfx-code address-mode repeat))
                   (= (gfx-ref sg sampler 0 address-w) (gfx-code address-mode clamp-to-edge)))
        (error "gap2 int sampler clamp failed")))
    (unless (and (= (gfx-ref sg sampler 0 compare-enable) 1)
                 (= (gfx-ref sg sampler 0 min-filter) (gfx-code filter linear))
                 (= (gfx-ref sg sampler 0 mipmap-mode) (gfx-code mipmap-mode none))
                 (= (gfx-ref sg sampler 0 anisotropy) 8.0)
                 (= (gfx-ref sg sampler 0 address-u) (gfx-code address-mode clamp-to-border))
                 (= (gfx-ref sg sampler 0 address-v) (gfx-code address-mode repeat))
                 (= (gfx-ref sg sampler 0 address-w) (gfx-code address-mode clamp-to-border)))
      (error "gap2 sampler restore failed"))
    (setf (gfx-ref sg sampler 0 mipmap-mode) (gfx-code mipmap-mode linear))
    (mxgfx-with-clamped-sampler sg 0 1 1
      (unless (= (gfx-ref sg sampler 0 mipmap-mode) (gfx-code mipmap-mode nearest))
        (error "gap2 linear mipmap-mode not clamped to nearest")))
    (unless (= (gfx-ref sg sampler 0 mipmap-mode) (gfx-code mipmap-mode linear))
      (error "gap2 linear mipmap-mode not restored")))

  ;; Gap 3: mxgfx-tex-layer-bytes / mxgfx-mip-bd (3D, 1-level, multi-level alignment vs gpuvk ref)
  (flet ((ref-layer-stride (comps w h d bl bh bd pitch is-3d levels)
           (if (not bl)
               (* pitch (dev.gpu.nvgpu::mx-tex-block-rows comps h) (if is-3d d 1))
               (let ((sum 0))
                 (dotimes (l levels)
                   (let* ((lw (max 1 (ash w (- l))))
                          (lh (max 1 (ash h (- l))))
                          (ld (if is-3d (max 1 (ash d (- l))) 1))
                          (lwb (dev.gpu.nvgpu::mx-tex-row-bytes comps lw))
                          (lrows (dev.gpu.nvgpu::mx-tex-block-rows comps lh))
                          (lbh (mxgfx-mip-bh bh lrows l))
                          (lbd (if is-3d (mxgfx-mip-bd bd ld l) 0)))
                     (setq sum (+ sum (dev.gpu.nvgpu:mx-bl-size lwb lrows ld lbh lbd)))))
                 (if (and (not is-3d) (> levels 1))
                     (let ((blk (ash 512 (mxgfx-mip-bh bh (dev.gpu.nvgpu::mx-tex-block-rows comps h) 0))))
                       (logand (+ sum (- blk 1)) (lognot (- blk 1))))
                     sum)))))
    (dolist (spec '((#x08 16 16 1 t 1 0 64 nil 5 3072)
                    (#x08 16 16 1 t 1 0 64 nil 1 1024)
                    (#x08 8 8 1 t 0 0 32 nil 4 2048)
                    (#x08 8 8 1 t 2 0 32 nil 1 512)
                    (#x08 32 16 1 t 2 0 128 nil 2 3072)
                    (#x08 1 1 1 t 4 0 64 nil 1 512)
                    (#x08 100 60 1 t 5 0 400 nil 3 nil)
                    (#x24 30 10 1 t 4 0 64 nil 3 nil)      ; BC1, 3 rows of blocks
                    (#x44 40 24 1 t 3 0 80 nil 2 nil)      ; ASTC 8x8, 3 rows of blocks
                    (#x08 16 16 1 t 1 3 64 nil 5 3072)     ; a block depth that no texture without depth has
                    (#x08 16 16 8 t 2 3 64 t 4 nil)
                    (#x08 16 16 8 t 1 2 64 t 1 nil)
                    (#x08 16 16 1 t 1 3 64 t 1 1024)       ; one slice: no block is deeper
                    (#x08 16 16 4 nil 0 0 64 t 1 4096)
                    (#x08 16 16 1 nil 0 0 64 nil 1 1024)))
      (let* ((comps (nth 0 spec)) (w (nth 1 spec)) (h (nth 2 spec)) (d (nth 3 spec))
             (bl (nth 4 spec)) (bh (nth 5 spec)) (bd (nth 6 spec)) (pitch (nth 7 spec))
             (is-3d (nth 8 spec)) (levels (nth 9 spec)) (fixed (nth 10 spec))
             (got (mxgfx-tex-layer-bytes comps w h d levels bl pitch bh bd is-3d))
             (want (ref-layer-stride comps w h d bl bh bd pitch is-3d levels)))
        (unless (and (= got want) (or (null fixed) (= got fixed)))
          (error "gap3 layer-bytes mismatch for ~S: got=~D want=~D fixed=~S"
                 spec got want fixed))))
    ;; Check 3D mip-bd shrinking parity with core:gfx-bl-level-bd across all levels
    (dotimes (l 4)
      (let ((ld (max 1 (ash 8 (- l)))))
        (unless (= (mxgfx-mip-bd 3 ld l) (gfx-bl-level-bd 8 3 l))
          (error "gap3 mip-bd mismatch at level ~D" l))))
    ;; 3D with levels has no padding at its end
    (let ((unaligned-3d (mxgfx-tex-layer-bytes #x08 16 16 8 4 t 64 2 3)))
      (unless (= unaligned-3d (let ((sum 0))
                                (dotimes (l 4 sum)
                                  (setq sum (+ sum (mxgfx-tex-level-bytes #x08 16 16 8 t 64 2 3 l))))))
        (error "gap3 default 3D tex-layer-bytes unexpectedly tail-aligned: ~D" unaligned-3d)))
    ;; the block of level 0 shrinks to what its height needs, as a card has it (nvrm_place3d_hw)
    (let ((l0 (mxgfx-tex-level-bytes #x08 16 16 1 t 0 4 0 0)))
      (unless (= l0 1024) (error "gap3 level-0 tex-level-bytes: got=~D want=1024" l0))))
;; Silent assertions for X-padding numeric-kind classification across MX-VX/TX/CT/ZT formats
(let ((vg (make-gfx))
      (x8b8g8r8-v (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-vertex-attribute-a dev.gpu.nvgpu::component-bit-widths dev.gpu.nvgpu::x8b8g8r8))
      (vx-cases (list (list (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-vertex-attribute-a dev.gpu.nvgpu::numerical-type dev.gpu.nvgpu::num-unorm) 0)
                      (list (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-vertex-attribute-a dev.gpu.nvgpu::numerical-type dev.gpu.nvgpu::num-snorm) 0)
                      (list (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-vertex-attribute-a dev.gpu.nvgpu::numerical-type dev.gpu.nvgpu::num-uscaled) 0)
                      (list (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-vertex-attribute-a dev.gpu.nvgpu::numerical-type dev.gpu.nvgpu::num-sscaled) 0)
                      (list (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-vertex-attribute-a dev.gpu.nvgpu::numerical-type dev.gpu.nvgpu::num-sint) 2)
                      (list (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-vertex-attribute-a dev.gpu.nvgpu::numerical-type dev.gpu.nvgpu::num-uint) 1))))
  (loop for entry in vx-cases
        for idx from 0
        do (let* ((nt (first entry))
                  (want (second entry))
                  (c0 (dev.gpu.nvgpu::mx-vertex-texfmt (logior x8b8g8r8-v (ash nt 6))))
                  (c1 (dev.gpu.nvgpu::mx-vertex-texfmt (logior x8b8g8r8-v (ash nt 6) #x200))))
             (unless (and (/= c0 0) (/= c1 0)
                          (= (core::texfmt-num-kind (core:texfmt-find c0)) want)
                          (= (mxgfx-texfmt-num-kind c0) want)
                          (= (mxgfx-texfmt-num-kind c1) want))
               (error "MX-VX-X8B8G8R8 num-kind mismatch for numerical-type ~D: got ~D/~D, want ~D"
                      nt (mxgfx-texfmt-num-kind c0) (mxgfx-texfmt-num-kind c1) want))
             (setf (gfx-ref vg vertex-attribute idx enable) 1
                   (gfx-ref vg vertex-attribute idx format) c0)))
  (unless (= (mxgfx-attr-types vg) (logior (ash 2 8) (ash 1 10)))
    (error "mxgfx-attr-types mismatch for MX-VX-X8B8G8R8-*: got #x~X, want #x600"
           (mxgfx-attr-types vg)))
  (dolist (tx-pair '((1 . 0) (2 . 0) (3 . 2) (4 . 1)))
    (let ((tc (dev.gpu.nvgpu::mx-texture-texfmt (logior #x07 (ash (car tx-pair) 7)))))
      (unless (and (/= tc 0) (= (mxgfx-texfmt-num-kind tc) (cdr tx-pair)))
        (error "MX-TX-X8B8G8R8 num-kind mismatch for r-data-type ~D: got ~D, want ~D"
               (car tx-pair) (mxgfx-texfmt-num-kind tc) (cdr tx-pair)))))
  (dolist (ct-pair `((,(dev.gpu.nvgpu::mx-color-texfmt (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-color-target-format dev.gpu.nvgpu::v dev.gpu.nvgpu::a8b8g8r8)) . 0)
                     (,(dev.gpu.nvgpu::mx-color-texfmt (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-color-target-format dev.gpu.nvgpu::v dev.gpu.nvgpu::x8b8g8r8)) . 0)
                     (,(dev.gpu.nvgpu::mx-color-texfmt (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-color-target-format dev.gpu.nvgpu::v dev.gpu.nvgpu::au8bu8gu8ru8)) . 1)
                     (,(dev.gpu.nvgpu::mx-color-texfmt (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-color-target-format dev.gpu.nvgpu::v dev.gpu.nvgpu::as8bs8gs8rs8)) . 2)
                     (,(dev.gpu.nvgpu::mx-zeta-texfmt (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-zt-format dev.gpu.nvgpu::v dev.gpu.nvgpu::z24s8)) . 0)
                     (,(dev.gpu.nvgpu::mx-zeta-texfmt (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-zt-format dev.gpu.nvgpu::v dev.gpu.nvgpu::x8z24)) . 0)
                     (,(dev.gpu.nvgpu::mx-zeta-texfmt (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-zt-format dev.gpu.nvgpu::v dev.gpu.nvgpu::s8)) . 0)))
    (unless (and (/= (car ct-pair) 0) (= (mxgfx-texfmt-num-kind (car ct-pair)) (cdr ct-pair)))
      (error "MX format #x~X num-kind mismatch: got ~D, want ~D"
             (car ct-pair) (mxgfx-texfmt-num-kind (car ct-pair)) (cdr ct-pair)))))

  ;; Wave 10: alpha-test code, pool bounds, prog-span-hash, load-shader-parts, tic-peek, stage-tex-key, sync-draw-texture
  (let ((ag (make-gfx)))
    (setf (gfx-ref ag alpha-test enable) 0)
    (chk "wave10-alpha-off" (= (gfx-alpha-test-code ag) 0))
    (setf (gfx-ref ag alpha-test enable) 1
          (gfx-ref ag alpha-test compare) 4)
    (chk "wave10-alpha-greater" (= (gfx-alpha-test-code ag) 5))
    (setf (gfx-ref ag alpha-test compare) 7)
    (chk "wave10-alpha-always" (= (gfx-alpha-test-code ag) 0)))
  (chk "wave10-pool-ok"
       (and (dev.gpu.nvgpu:mx-pool-ok-p +tic-pool+ 0)
            (not (dev.gpu.nvgpu:mx-pool-ok-p 0 0))
            (not (dev.gpu.nvgpu:mx-pool-ok-p dev.gpu.nvgpu:+gmmu-va-limit+ 0))))
  (let ((code (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
        (pe (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0))
        (pd (make-array 4 :element-type '(unsigned-byte 32) :initial-element 0)))
    (chk "wave10-load-parts-single"
         (and (= (dev.gpu.nvgpu:mx-load-shader-parts 0 +shader-b+ 4 code pe pd) 1)
              (= (aref pe 0) 0) (= (aref pd 0) 4)))
    (chk "wave10-load-parts-dual"
         (and (= (dev.gpu.nvgpu:mx-load-shader-parts +shader-a+ +shader-b+ 4 code pe pd) 2)
              (= (aref pe 0) 0) (= (aref pd 0) 4)
              (= (aref pe 1) 4) (= (aref pd 1) 8))))
  (multiple-value-bind (wb wa h lo span)
      (dev.gpu.nvgpu:mx-prog-span-hash +shader-a+ +shader-b+ 20 2 2048 0 0 2048 2051 2)
    (chk "wave10-prog-span-hash"
         (and (= wb 28) (= wa 26) (/= h 0) (= lo +shader-a+)
              (= span (- (+ +shader-b+ (* 4 28)) +shader-a+)))))
  (let ((tic-out (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)))
    (multiple-value-bind (ok code comps taddr swz-r) (dev.gpu.nvgpu:mx-tic-peek +ch+ 4 tic-out)
      (chk "wave10-tic-peek"
           (and ok (/= code 0) (/= comps 0) (= taddr #x600000)
                (= swz-r (gfx-code component-swizzle r)))))
    (multiple-value-bind (bad-ok _1 _2 _3 _4) (dev.gpu.nvgpu:mx-tic-peek +ch+ #xFFFFFF tic-out)
      (declare (ignore _1 _2 _3 _4))
      (chk "wave10-tic-peek-oob" (not bad-ok))))
  (chk "wave10-pack-stage-tex-key"
       (= (dev.gpu.nvgpu:mx-pack-stage-tex-key ((gfx-code shade-stage fragment) u w (if (= u 1) 5 #xFFFFFFFF) 32)
            (if (= w 5) 2 0))
          (ash 2 34)))
  (let ((dg (make-gfx)))
    (mxgfx-sync-draw-texture +ch+ dg)
    (chk "wave10-sync-draw-texture"
         (and (= (gfx-ref dg color-target count) 2)
              (= (gfx-ref dg viewport 0 width) 1280.0))))

  ;; Slice 4 (silent): upload window/band/slice sizing, BL staging, corner math/refusal, keys, input sync, MS helpers
  (let ((win #x1000000))
    (unless (and (gfx-detile-region-full-fits-p win nil t 0 0 1 1024 1024 0 0)
                 (not (gfx-detile-region-full-fits-p win nil t 0 0 1 (* 32 1024 1024) (* 32 1024 1024) 0 0))
                 (gfx-detile-region-slice-fits-p win nil t 0 0 4 4096 4096 0 0)
                 (not (gfx-detile-region-slice-fits-p win nil t 0 0 1 4096 4096 0 0))
                 (gfx-detile-region-band-fits-p win nil t 0 0 4096 4096 0 0)
                 (> (dev.gpu.nvgpu:mx-band-step win nil t 0 0 4096 4096 16384 4096 0 1 0 4) 0)
                 (> (dev.gpu.nvgpu:mx-band-step win t t 0 0 4096 4096 16384 4096 3 1 0 4) 0)
                 (= (dev.gpu.nvgpu:mx-band-step win nil t 0 0 (* 16 1024 1024) 1 (* 16 1024 1024) 1 0 1 0 4) 0))
      (error "slice4 region/band sizing check failed")))
  (let ((staged-calls 0) (staged-bytes 0))
    (flet ((rec-put (dst src bytes)
             (declare (ignore dst src))
             (setq staged-calls (+ staged-calls 1) staged-bytes (+ staged-bytes bytes))))
      (dev.gpu.nvgpu:mx-stage-bl-gob-rows rec-put 64 #x10000 128 1 0 2)
      (unless (and (= staged-calls 4) (= staged-bytes 2048))
        (error "slice4 stage-bl-gob-rows failed: calls=~D bytes=~D" staged-calls staged-bytes))
      (setq staged-calls 0 staged-bytes 0)
      (dev.gpu.nvgpu:mx-stage-bl-slice rec-put 64 #x10000 4096 128 8 0 0 1)
      (unless (and (= staged-calls 1) (= staged-bytes 4096))
        (error "slice4 stage-bl-slice bd=0 failed"))
      (setq staged-calls 0 staged-bytes 0)
      (dev.gpu.nvgpu:mx-stage-bl-slice rec-put 64 #x10000 4096 128 8 1 1 1)
      (unless (and (= staged-calls 2) (= staged-bytes 2048))
        (error "slice4 stage-bl-slice bd=1 failed: calls=~D bytes=~D" staged-calls staged-bytes))))
  (unless (and (= (gfx-corner-share 1 2) (f32-bits 0.5))
               (= (gfx-corner-edge 0 4) 0)
               (>= (bits-f32 (gfx-corner-edge 2 4)) 0.375))
    (error "slice4 corner math check failed"))
  (let ((cg (make-gfx))
        (tsc (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)))
    (setf (gfx-ref cg sampler 0 address-u) (gfx-code address-mode clamp-to-edge)
          (gfx-ref cg sampler 0 address-v) (gfx-code address-mode clamp-to-edge)
          (gfx-ref cg sampler 0 min-filter) (gfx-code filter nearest)
          (gfx-ref cg sampler 0 mag-filter) (gfx-code filter nearest)
          (gfx-ref cg sampler 0 anisotropy) 1.0
          (gfx-ref cg sampler 0 compare-enable) 0
          (gfx-ref cg texture 0 unnormalized) 0
          (gfx-ref cg texture 0 kind) (gfx-code texture-kind d2)
          (gfx-ref cg texture 0 depth) 1
          (gfx-ref cg texture 0 levels) 1
          (gfx-ref cg texture 0 width) 64
          (gfx-ref cg texture 0 height) 64)
    (unless (= (dev.gpu.nvgpu:mx-corner-refusal cg 0 128 128 t tsc) (dev.gpu.nvgpu:+mx-corner-ok+))
      (error "slice4 corner-refusal expected ok"))
    (setf (gfx-ref cg sampler 0 address-u) (gfx-code address-mode repeat))
    (unless (= (dev.gpu.nvgpu:mx-corner-refusal cg 0 128 128 t tsc) (dev.gpu.nvgpu:+mx-corner-wrap+))
      (error "slice4 corner-refusal expected wrap"))
    (setf (gfx-ref cg color-target count) 1
          (gfx-ref cg pass width) 128 (gfx-ref cg pass height) 64
          (gfx-ref cg attachment 0 address) #x20000000
          (gfx-ref cg color-target 0 format) #x100D5)
    (when (= (gfx-pass-targets-key cg 1 0) (gfx-pass-targets-key cg 2 0))
      (error "slice4 pass-targets-key did not distinguish target count"))
    (let ((reads 0))
      (flet ((on-read (a s) (declare (ignore a s)) (setq reads (+ reads 1))))
        (setf (gfx-ref cg vertex-buffer 0 address) dev.gpu.nvgpu:+gmmu-va-limit+
              (gfx-ref cg vertex-buffer 0 size) 64
              (gfx-ref cg vertex-buffer 1 address) #x10000
              (gfx-ref cg vertex-buffer 1 size) 64
              (gfx-ref cg index address) dev.gpu.nvgpu:+gmmu-va-limit+
              (gfx-ref cg index size) 16
              (gfx-ref cg constant-buffer 0 address) #x20000
              (gfx-ref cg constant-buffer 0 size) 64)
        (gfx-sync-draw-inputs cg dev.gpu.nvgpu:+gmmu-va-limit+ t on-read)
        (unless (and (= (gfx-ref cg vertex-buffer 0 address) 0)
                     (= (gfx-ref cg index address) 0)
                     (= reads 2))
          (error "slice4 sync-draw-inputs failed: reads=~D" reads)))))
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-anti-alias-enable) 1)
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-anti-alias)
            (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-anti-alias dev.gpu.nvgpu::samples dev.gpu.nvgpu::mode-2x2))
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-zt-size-a) 2560)
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-zt-size-b) 1440)
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-attribute-point-size) 0)
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-viewport-coordinate-swizzle 0)
            (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::set-viewport-coordinate-swizzle
                          (dev.gpu.nvgpu::x dev.gpu.nvgpu::pos-x) (dev.gpu.nvgpu::y dev.gpu.nvgpu::pos-y)
                          (dev.gpu.nvgpu::z dev.gpu.nvgpu::pos-z) (dev.gpu.nvgpu::w dev.gpu.nvgpu::pos-w)))
  (run-pb)
  (let ((mg (make-gfx)))
    (setf (gfx-ref mg primitive topology) (gfx-code topology point-list)
          (gfx-ref mg pass width) 1280 (gfx-ref mg pass height) 720
          (gfx-ref mg depth-attachment address) #x30000000
          (gfx-ref mg depth-target format) #x10014)
    (unless (and (= (dev.gpu.nvgpu:mx-fixed-point-size-p +ch+ mg) 2)
                 (= (dev.gpu.nvgpu:mx-vs-swizzle-key +ch+) 0)
                 (= (dev.gpu.nvgpu:mx-raster-samples +ch+) 4)
                 (= (dev.gpu.nvgpu:mx-depth-samples +ch+ mg) 4)
                 (= (dev.gpu.nvgpu:mx-sample-pos-byte +ch+ 4 0 0) #x26)
                 (dev.gpu.nvgpu:mx-ms-special-p +ch+ mg))
      (error "slice4 MS / key helpers check failed"))
    (let ((tic-buf (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))
          (tsc-buf (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)))
      (flet ((u-none (e u) (declare (ignore e u)) #xFFFFFFFF)
             (b-none (e u) (declare (ignore e u)) #xFFFFFFFF)
             (t-none (a) (declare (ignore a)) nil))
        (unless (= (dev.gpu.nvgpu:mx-stage-unit-key mg +ch+ (gfx-code shade-stage vertex) 0 0 u-none b-none mxgfx-unit-handle t-none tic-buf tsc-buf) 1)
          (error "slice4 stage-unit-key empty expected 1"))
        (unless (= (dev.gpu.nvgpu:mx-stage-unit-key mg +ch+ (gfx-code shade-stage fragment) 0 1 u-none b-none mxgfx-unit-handle t-none tic-buf tsc-buf) 0)
          (error "slice4 stage-unit-key fs-corner expected 0")))))

;; CLEAR_SURFACE with 4-bit mrt-select >= 8 must mask off the color aspect (RT_CONTROL only maps 0..7)
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-render-enable-override)
          (dev.gpu.nvgpu:mxv :3d dev.gpu.nvgpu::set-render-enable-override dev.gpu.nvgpu::mode dev.gpu.nvgpu::always-render))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::clear-surface)
          (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::clear-surface
                        (dev.gpu.nvgpu::z-enable 1) (dev.gpu.nvgpu::r-enable 1)
                        (dev.gpu.nvgpu::mrt-select 10)))
(run-pb)
(chk "clear-surface-mrt-select-oob" (= (gfx-ref dev.gpu.nvgpu:*mx-gfx* clear aspects) 2))
(emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::clear-surface)
          (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::clear-surface
                        (dev.gpu.nvgpu::z-enable 1) (dev.gpu.nvgpu::r-enable 1)
                        (dev.gpu.nvgpu::mrt-select 7)))
(run-pb)
(chk "clear-surface-mrt-select-7" (= (gfx-ref dev.gpu.nvgpu:*mx-gfx* clear aspects) 3))

;; SET_API_MANDATED_EARLY_Z (#x84) -> core:gfx (depth early-z)
(let ((mg (make-gfx)))
  (dev.gpu.nvgpu:mx-3d-method +ch+ (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-api-mandated-early-z) 1 1)
  (dev.gpu.nvgpu:mx-derive-tests +ch+ mg)
  (chk "early-z-on" (= (gfx-ref mg depth early-z) 1))
  (dev.gpu.nvgpu:mx-3d-method +ch+ (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-api-mandated-early-z) 0 1)
  (dev.gpu.nvgpu:mx-derive-tests +ch+ mg)
  (chk "early-z-off" (= (gfx-ref mg depth early-z) 0)))

;; Maxwell 3D texture barriers invoke mx-texture-barrier hook cleanly
(dev.gpu.nvgpu:mx-3d-method +ch+ (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::invalidate-texture-data-cache-no-wfi) 0 1)
(dev.gpu.nvgpu:mx-3d-method +ch+ (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::tiled-cache-barrier) 0 1)
(chk "tex-barrier-methods-accepted" t)

;; TCS/TES mxgfx-prog-key mixes high tex-types bits (56..63, units 28..31)
(chk "mxgfx-prog-key-tcs-u29"
     (/= (isel::mxgfx-prog-key (gfx-code shade-stage tess-control) #x1234 0)
         (isel::mxgfx-prog-key (gfx-code shade-stage tess-control) #x1234 (ash 1 58))))
(chk "mxgfx-prog-key-tes-u29"
     (/= (isel::mxgfx-prog-key (gfx-code shade-stage tess-eval) #x1234 0)
         (isel::mxgfx-prog-key (gfx-code shade-stage tess-eval) #x1234 (ash 1 58))))

;; Fixed tessellation levels (#xC9..#xCE): reset defaults to 1.0f and derive into core:gfx
(progn
  (dev.gpu.nvgpu:mx-3d-reset +ch+)
  (chk "tess-levels-reset-1f"
       (and (= (dev.gpu.nvgpu::reg-3d +ch+ dev.gpu.nvgpu::set-tessellation-lod-u0-or-density) #x3F800000)
            (= (dev.gpu.nvgpu::reg-3d +ch+ dev.gpu.nvgpu::set-tessellation-lod-v0-or-detail) #x3F800000)
            (= (dev.gpu.nvgpu::reg-3d +ch+ dev.gpu.nvgpu::set-tessellation-lod-u1-or-w0) #x3F800000)
            (= (dev.gpu.nvgpu::reg-3d +ch+ dev.gpu.nvgpu::set-tessellation-lod-v1) #x3F800000)
            (= (dev.gpu.nvgpu::reg-3d +ch+ dev.gpu.nvgpu::set-tg-lod-interior-u) #x3F800000)
            (= (dev.gpu.nvgpu::reg-3d +ch+ dev.gpu.nvgpu::set-tg-lod-interior-v) #x3F800000)))
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-tessellation-lod-u0-or-density) #x40000000)
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-tessellation-lod-v0-or-detail) #x40400000)
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-tessellation-lod-u1-or-w0) #x40800000)
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-tessellation-lod-v1) #x40A00000)
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-tg-lod-interior-u) #x40C00000)
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-tg-lod-interior-v) #x40E00000)
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-pipeline-shader 2) 0)
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-pipeline-shader 3)
            (dev.gpu.nvgpu:mxw :3d dev.gpu.nvgpu::set-pipeline-shader (dev.gpu.nvgpu::enable dev.gpu.nvgpu::true)))
  (emit-reg (dev.gpu.nvgpu:mxr :3d dev.gpu.nvgpu::set-pipeline-program 3) #x1000)
  (run-pb)
  (let ((tg (make-gfx)))
    (dev.gpu.nvgpu::mx-derive-input +ch+ tg (gfx-code topology patch-list))
    (chk "tess-levels-derive-gfx"
         (and (= (f32-bits (gfx-ref tg tess-level-outer 0 value)) #x40000000)
              (= (f32-bits (gfx-ref tg tess-level-outer 1 value)) #x40400000)
              (= (f32-bits (gfx-ref tg tess-level-outer 2 value)) #x40800000)
              (= (f32-bits (gfx-ref tg tess-level-outer 3 value)) #x40A00000)
              (= (f32-bits (gfx-ref tg tess-level-inner 0 value)) #x40C00000)
              (= (f32-bits (gfx-ref tg tess-level-inner 1 value)) #x40E00000)))
    (chk "tess-no-tcs-tes-only"
         (and (= (gfx-ref tg program (gfx-code shade-stage tess-control) identity) 0)
              (/= (gfx-ref tg program (gfx-code shade-stage tess-eval) identity) 0)))))

(format t "isel_mxgfx: ~D checks, ~D fails~%" *checks* *fails*)
