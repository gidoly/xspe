;;;; gs_vk_gpu.lisp - live Vulkan GPU test for 3-stage VS+GS+FS point-to-quad expansion.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun gs-vk-put-vertex (off x y z w r g b a)
  (declare (type u32 off x y z w r g b a))
  (host-vkp-put32 off x)
  (host-vkp-put32 (wrap 32 (+ off 4)) y)
  (host-vkp-put32 (wrap 32 (+ off 8)) z)
  (host-vkp-put32 (wrap 32 (+ off 12)) w)
  (host-vkp-put32 (wrap 32 (+ off 16)) r)
  (host-vkp-put32 (wrap 32 (+ off 20)) g)
  (host-vkp-put32 (wrap 32 (+ off 24)) b)
  (host-vkp-put32 (wrap 32 (+ off 28)) a)
  0)

(defun gs-vk-compile-mod (p stage)
  (declare (type present p) (type u32 stage))
  (let ((n (isel:grvspv-compile-iface stage)))
    (declare (type u32 n))
    (when (= n 0) (return-from gs-vk-compile-mod 0))
    (let* ((a *present-arena*)
           (code (vk-alloc a "uint32_t" n)))
      (when (= (vka-overflow a) 1) (vka-reset a) (return-from gs-vk-compile-mod 0))
      (dotimes (i n)
        (vk-set a "uint32_t" (vk-elt "uint32_t" code i) (aref isel:*gs-words* i)))
      (prog1 (vk-emit-shader-module a (pr-device p) code (* 4 n))
        (vka-reset a)))))

(defun gs-vk-build-vs ()
  (let ((f isel:*gs-iface*))
    (shade-iface-reset f (gfx-code shade-stage vertex))
    (shade-iface-input f 0 (gfx-code shade-slot attribute) 0 0)
    (shade-iface-input f 1 (gfx-code shade-slot attribute) 1 0)
    (shade-iface-output f 0 (gfx-code shade-slot position) 0)
    (shade-iface-output f 1 (gfx-code shade-slot varying) 0))
  (isel:grv-reset)
  (let ((s (isel:grv "state0" :imm 0)))
    (declare (type u32 s))
    (dotimes (c 4) (setq s (isel:grv "output" s (isel:grv "input" :imm c) :imm c)))
    (dotimes (c 4) (setq s (isel:grv "output" s (isel:grv "input" :imm (+ 4 c)) :imm (+ 4 c))))
    (isel:grv-root s)))

(defun gs-vk-build-gs ()
  (let ((f isel:*gs-iface*))
    (shade-iface-reset f (gfx-code shade-stage geometry))
    (setf (sif-gs-in-prim f) (gfx-code topology point-list)
          (sif-gs-out-prim f) (gfx-code topology triangle-strip)
          (sif-gs-max-verts f) 4
          (sif-gs-invocations f) 1
          (sif-gs-stream-mask f) 1)
    (shade-iface-input f 0 (gfx-code shade-slot position) 0 0)
    (shade-iface-input f 1 (gfx-code shade-slot varying) 0 0)
    (shade-iface-output f 0 (gfx-code shade-slot position) 0)
    (shade-iface-output f 1 (gfx-code shade-slot varying) 0))
  (isel:grv-reset)
  (let* ((s (isel:grv "state0" :imm 0))
         (v0 (isel:grv "const" :imm 0))
         (cx (isel:grv "input-v" v0 :imm 0))
         (cy (isel:grv "input-v" v0 :imm 1))
         (cz (isel:grv "input-v" v0 :imm 2))
         (cw (isel:grv "input-v" v0 :imm 3))
         (cr (isel:grv "input-v" v0 :imm 4))
         (cg (isel:grv "input-v" v0 :imm 5))
         (cb (isel:grv "input-v" v0 :imm 6))
         (ca (isel:grv "input-v" v0 :imm 7))
         (pos-h (isel:grv "const" :imm #x3F000000))
         (neg-h (isel:grv "const" :imm #xBF000000))
         (x-lo (isel:grv "fadd" cx neg-h))
         (x-hi (isel:grv "fadd" cx pos-h))
         (y-lo (isel:grv "fadd" cy neg-h))
         (y-hi (isel:grv "fadd" cy pos-h)))
    (declare (type u32 s v0 cx cy cz cw cr cg cb ca pos-h neg-h x-lo x-hi y-lo y-hi))
    (dotimes (v 4)
      (let ((vx (if (= (logand v 1) 0) x-lo x-hi))
            (vy (if (< v 2) y-lo y-hi)))
        (declare (type u32 vx vy))
        (setq s (isel:grv "output" s vx :imm 0))
        (setq s (isel:grv "output" s vy :imm 1))
        (setq s (isel:grv "output" s cz :imm 2))
        (setq s (isel:grv "output" s cw :imm 3))
        (setq s (isel:grv "output" s cr :imm 4))
        (setq s (isel:grv "output" s cg :imm 5))
        (setq s (isel:grv "output" s cb :imm 6))
        (setq s (isel:grv "output" s ca :imm 7))
        (setq s (isel:grv "emit-vertex" s :imm 0))))
    (setq s (isel:grv "end-primitive" s :imm 0))
    (isel:grv-root s)))

(defun gs-vk-build-fs ()
  (let ((f isel:*gs-iface*))
    (shade-iface-reset f (gfx-code shade-stage fragment))
    (shade-iface-input f 0 (gfx-code shade-slot varying) 0 0)
    (shade-iface-output f 0 (gfx-code shade-slot color) 0))
  (isel:grv-reset)
  (let* ((s (isel:grv "state0" :imm 0))
         (z (isel:grv "const" :imm 0))
         (r (isel:grv "input" :imm 0))
         (a (isel:grv "input" :imm 3)))
    (declare (type u32 s z r a))
    (setq s (isel:grv "output" s z :imm 0))
    (setq s (isel:grv "output" s r :imm 1))
    (setq s (isel:grv "output" s z :imm 2))
    (setq s (isel:grv "output" s a :imm 3))
    (isel:grv-root s)))

(declaim (type core:gfx *gs-vk-gfx*))
(defvar *gs-vk-gfx* (make-gfx))

(define-entry main "main" ()
  (let ((rc (present-open 64 64 2)))
    (declare (type s32 rc))
    (when (< rc 0)
      (host-write-string "SKIP: present-open") (host-newline)
      (return-from main 0))
    (when (= (host-vkp-geom-ok) 0)
      (host-write-string "SKIP: no geometryShader") (host-newline)
      (present-close)
      (return-from main 0))
    (let* ((p *present*)
           (img (present-target p #x1000 64 64 #x100F3))
           (g *gs-vk-gfx*))
      (declare (type u32 img))
      (when (= img 0)
        (host-write-string "FAIL: present-target") (host-newline)
        (present-close)
        (return-from main 1))
      (present-frame p)
      (gs-vk-build-vs)
      (let ((vs (gs-vk-compile-mod p (gfx-code shade-stage vertex))))
        (declare (type u64 vs))
        (gs-vk-build-gs)
        (let ((gs (gs-vk-compile-mod p (gfx-code shade-stage geometry))))
          (declare (type u64 gs))
          (gs-vk-build-fs)
          (let ((fs (gs-vk-compile-mod p (gfx-code shade-stage fragment)))
                (vb-off (present-upload-block p 32)))
            (declare (type u64 fs) (type u32 vb-off))
            (when (or (= vs 0) (= gs 0) (= fs 0) (= vb-off #xFFFFFFFF))
              (host-write-string "FAIL: grvspv gs shader compile failed") (host-newline)
              (present-close)
              (return-from main 1))
            (gs-vk-put-vertex vb-off #x00000000 #x00000000 #x00000000 #x3F800000
                              #x3F800000 #x00000000 #x00000000 #x3F800000)
            (setf (gfx-ref g pass width) 64
                  (gfx-ref g pass height) 64
                  (gfx-ref g pass layers) 1
                  (gfx-color-target-count g) 1
                  (gfx-ref g color-target 0 format) #x100F3
                  (gfx-ref g attachment 0 address) #x1000
                  (gfx-ref g blend count) 1
                  (gfx-ref g blend 0 write-enable) 1
                  (gfx-ref g blend 0 write-mask) #xF)
            (when (= (present-pass p g) 0)
              (host-write-string "FAIL: present-pass") (host-newline)
              (present-close)
              (return-from main 1))
            (present-clear-pass-rect p 1 0 0.0 0.0 0.0 1.0 1.0 0 0 0 64 64)
            (setf (gfx-ref g program (gfx-code shade-stage vertex) identity) vs
                  (gfx-ref g program (gfx-code shade-stage geometry) identity) gs
                  (gfx-ref g program (gfx-code shade-stage fragment) identity) fs
                  (gfx-ref g color-target 0 format) (vk-value VK_FORMAT_R8G8B8A8_UNORM)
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
                  (gfx-primitive-topology g) (gfx-code topology point-list)
                  (gfx-raster-cull-mode g) (gfx-code cull-mode none)
                  (gfx-raster-depth-clip g) 1
                  (gfx-multisample-samples g) 1
                  (gfx-multisample-sample-mask g) 1
                  (gfx-vertex-binding-count g) 1
                  (gfx-ref g vertex-binding 0 stride) 32
                  (gfx-ref g vertex-attribute 0 enable) 1
                  (gfx-ref g vertex-attribute 0 binding) 0
                  (gfx-ref g vertex-attribute 0 format) (vk-value VK_FORMAT_R32G32B32A32_SFLOAT)
                  (gfx-ref g vertex-attribute 0 offset) 0
                  (gfx-ref g vertex-attribute 1 enable) 1
                  (gfx-ref g vertex-attribute 1 binding) 0
                  (gfx-ref g vertex-attribute 1 format) (vk-value VK_FORMAT_R32G32B32A32_SFLOAT)
                  (gfx-ref g vertex-attribute 1 offset) 16)
            (let ((a *present-arena*) (cb (pr-cb p)))
              (declare (type u64 cb))
              (when (= (present-use-pipeline p a cb g) 0)
                (host-write-string "FAIL: present-use-pipeline") (host-newline)
                (present-close)
                (return-from main 1))
              (present-emit-dynamic-state p a cb 0.0 0.0 64.0 64.0 0.0 1.0 0 0 64 64 0 0 0 0 0 0 0 1 0.0 0.0 0.0 0.0)
              (vk-emit-vertex-buffer a cb 0 (present-upload-buffer-of p vb-off) (present-upload-local p vb-off))
              (vk-emit-draw a cb 1 1 0 0)
              (vka-reset a))
            (present-end-pass p)
            (host-vkp-read-image img 64 64 0 4)
            (present-flush p)
            (host-vkp-wait)
            (present-frame-end p 0)
            (let ((bg (host-vkp-get (* 4 (+ 2 (* 2 64))) 4))
                  (quad (host-vkp-get (* 4 (+ 32 (* 32 64))) 4)))
              (declare (type u32 bg quad))
              (host-write-string "bg=#x") (host-write-hex bg 8)
              (host-write-string " quad=#x") (host-write-hex quad 8)
              (host-newline)
              (host-vk-destroy-shader-module (pr-device p) vs 0)
              (host-vk-destroy-shader-module (pr-device p) gs 0)
              (host-vk-destroy-shader-module (pr-device p) fs 0)
              (present-close)
              (when (or (/= bg #xFF000000) (/= quad #xFF00FF00))
                (host-write-string "FAIL: pixel mismatch") (host-newline))))))))
  0)
