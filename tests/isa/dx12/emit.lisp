;;;; emit.lisp - end-to-end static Lisp program lowered by ctil --emit for dx12_trace.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :isa.dx12)

(defvar *arena* (make-dx12-arena))
(declaim (type dx12-arena *arena*))
(defvar *state* (make-gfx))
(declaim (type gfx *state*))

(defun setup-dx12-state (g)
  (let ((gfx g))
    (setf (gs program 0 identity) #x10000
          (gs program 1 identity) #x20000
          (gs primitive topology) (gfx-code topology triangle-list)
          (gs vertex-binding count) 1
          (gs vertex-binding 0 stride) 32
          (gs vertex-binding 0 input-rate) (gfx-code input-rate vertex)
          (gs vertex-binding 0 divisor) 1
          (gs vertex-attribute 0 enable) 1
          (gs vertex-attribute 0 binding) 0
          (gs vertex-attribute 0 format) (dx12-value "DXGI_FORMAT_R32G32B32_FLOAT")
          (gs vertex-attribute 0 offset) 0
          (gs raster polygon-mode-front) (gfx-code polygon-mode fill)
          (gs raster polygon-mode-back) (gfx-code polygon-mode fill)
          (gs raster cull-mode) (gfx-code cull-mode back)
          (gs raster front-face) (gfx-code front-face counter-clockwise)
          (gs raster depth-clip) 1
          (gs depth-bias enable) 1
          (gs depth-bias constant) -2.0
          (gs depth-bias clamp) 0.5
          (gs depth-bias slope) 1.25
          (gs depth test) 1
          (gs depth write) 1
          (gs depth compare) (gfx-code compare-op less-or-equal)
          (gs stencil test) 1
          (gs stencil-face 0 fail-op) (gfx-code stencil-op keep)
          (gs stencil-face 0 depth-fail-op) (gfx-code stencil-op increment-and-clamp)
          (gs stencil-face 0 pass-op) (gfx-code stencil-op replace)
          (gs stencil-face 0 compare) (gfx-code compare-op equal)
          (gs stencil-face 0 compare-mask) #xF0
          (gs stencil-face 0 write-mask) #x0F
          (gs stencil-face 1 fail-op) (gfx-code stencil-op zero)
          (gs stencil-face 1 depth-fail-op) (gfx-code stencil-op decrement-and-wrap)
          (gs stencil-face 1 pass-op) (gfx-code stencil-op invert)
          (gs stencil-face 1 compare) (gfx-code compare-op not-equal)
          (gs stencil-face 1 compare-mask) #xF0
          (gs stencil-face 1 write-mask) #x0F
          (gs multisample samples) 1
          (gs multisample sample-mask) #xFFFFFFFF
          (gs color-target count) 1
          (gs color-target 0 format) (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")
          (gs depth-target format) (dx12-value "DXGI_FORMAT_D24_UNORM_S8_UINT")
          (gs blend count) 1
          (gs blend 0 enable) 1
          (gs blend 0 src-color) (gfx-code blend-factor src-alpha)
          (gs blend 0 dst-color) (gfx-code blend-factor one-minus-src-alpha)
          (gs blend 0 color-op) (gfx-code blend-op add)
          (gs blend 0 src-alpha) (gfx-code blend-factor one)
          (gs blend 0 dst-alpha) (gfx-code blend-factor zero)
          (gs blend 0 alpha-op) (gfx-code blend-op add)
          (gs blend 0 write-mask) #xF
          (gs blend 0 write-enable) 1
          (gs sampler 0 address-u) (gfx-code address-mode repeat)
          (gs sampler 0 address-v) (gfx-code address-mode clamp-to-edge)
          (gs sampler 0 address-w) (gfx-code address-mode clamp-to-edge)
          (gs sampler 0 min-filter) (gfx-code filter linear)
          (gs sampler 0 mag-filter) (gfx-code filter linear)
          (gs sampler 0 mipmap-mode) (gfx-code mipmap-mode linear)
          (gs sampler 0 max-lod) 8.0)))

(define-entry main "main" ()
  (let ((a *arena*)
        (g *state*)
        (dev #xDE71CE)
        (cmd #xC011D))
    (dx12a-init a)
    (setup-dx12-state g)
    (let* ((rs (dx12-emit-empty-root-signature a dev
                 (dx12-value "D3D12_ROOT_SIGNATURE_FLAG_ALLOW_INPUT_ASSEMBLER_INPUT_LAYOUT")))
           (pso (dx12-emit-graphics-pipeline a dev rs g 128 64)))
      (dx12-emit-bind-root-signature cmd rs)
      (dx12-emit-bind-pipeline cmd pso)
      (dx12-emit-viewport a cmd 0.0 0.0 800.0 600.0 0.0 1.0)
      (dx12-emit-scissor a cmd 10 20 400 300)
      (dx12-emit-blend-factor a cmd 0.25 0.5 0.75 1.0)
      (dx12-emit-stencil-ref cmd #x42)
      (dx12-emit-vertex-buffer a cmd 0 #x10000 1024 32)
      (dx12-emit-index-buffer a cmd #x20000 256 (gfx-code index-type uint16))
      (dx12-emit-clear-rtv a cmd #x3000 0.0 0.5 1.0 1.0 0 0 800 600)
      (dx12-emit-clear-dsv a cmd #x4000 3 1.0 0 0 0 800 600)
      (dx12-emit-draw cmd (gfx-code topology triangle-list) 0 3 1 0)
      (dx12-emit-draw-indexed cmd (gfx-code topology triangle-strip) 6 2 0 -1 0)
      (dx12-emit-sampler a dev g 0 #x5000))
    (dx12a-reset a)))
