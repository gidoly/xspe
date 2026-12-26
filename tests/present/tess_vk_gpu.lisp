;;;; tess_vk_gpu.lisp - live RTX 4090 Vulkan GPU test for 4-stage VS+TCS+TES+FS tessellation.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun tess-vk-put-vertex (off x y z w r g b a)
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

(defun tess-vk-compile-mod (p stage)
  (declare (type present p) (type u32 stage))
  (let ((n (isel:grvspv-compile-iface stage)))
    (declare (type u32 n))
    (when (= n 0) (return-from tess-vk-compile-mod 0))
    (let* ((a *present-arena*)
           (code (vk-alloc a "uint32_t" n)))
      (when (= (vka-overflow a) 1) (vka-reset a) (return-from tess-vk-compile-mod 0))
      (dotimes (i n)
        (vk-set a "uint32_t" (vk-elt "uint32_t" code i) (aref isel:*gs-words* i)))
      (prog1 (vk-emit-shader-module a (pr-device p) code (* 4 n))
        (vka-reset a)))))

(defun tess-vk-build-vs ()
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

(defun tess-vk-build-tcs ()
  (let ((f isel:*gs-iface*))
    (shade-iface-reset f (gfx-code shade-stage tess-control))
    (setf (sif-tess-domain f) (gfx-code tess-domain tri)
          (sif-tess-patch-verts f) 3)
    (shade-iface-input f 0 (gfx-code shade-slot position) 0 0)
    (shade-iface-input f 1 (gfx-code shade-slot varying) 0 0)
    (shade-iface-input f 2 (gfx-code shade-slot invocation-id) 0 0)
    (shade-iface-output f 0 (gfx-code shade-slot position) 0)
    (shade-iface-output f 1 (gfx-code shade-slot varying) 0)
    (shade-iface-output f 2 (gfx-code shade-slot tess-level-outer) 0)
    (shade-iface-output f 3 (gfx-code shade-slot tess-level-inner) 0))
  (isel:grv-reset)
  (let* ((s (isel:grv "state0" :imm 0))
         (iid (isel:grv "input" :imm 8))
         (f2 (isel:grv "const" :imm #x40000000)))
    (declare (type u32 s iid f2))
    (dotimes (c 4) (setq s (isel:grv "tess-out-store" s iid (isel:grv "input-v" iid :imm c) :imm c)))
    (dotimes (c 4) (setq s (isel:grv "tess-out-store" s iid (isel:grv "input-v" iid :imm (+ 4 c)) :imm (+ 4 c))))
    (setq s (isel:grv "tess-barrier" s :imm 0))
    (setq s (isel:grv "tess-patch-store" s f2 :imm 8))
    (setq s (isel:grv "tess-patch-store" s f2 :imm 9))
    (setq s (isel:grv "tess-patch-store" s f2 :imm 10))
    (setq s (isel:grv "tess-patch-store" s f2 :imm 12))
    (isel:grv-root s)))

(defun tess-vk-build-tes ()
  (let ((f isel:*gs-iface*))
    (shade-iface-reset f (gfx-code shade-stage tess-eval))
    (setf (sif-tess-domain f) (gfx-code tess-domain tri)
          (sif-tess-spacing f) (gfx-code tess-spacing equal)
          (sif-tess-winding f) (gfx-code tess-winding cw)
          (sif-tess-patch-verts f) 3)
    (shade-iface-input f 0 (gfx-code shade-slot position) 0 0)
    (shade-iface-input f 1 (gfx-code shade-slot varying) 0 0)
    (shade-iface-input f 2 (gfx-code shade-slot tess-coord) 0 0)
    (shade-iface-output f 0 (gfx-code shade-slot position) 0)
    (shade-iface-output f 1 (gfx-code shade-slot varying) 0))
  (isel:grv-reset)
  (let* ((s (isel:grv "state0" :imm 0))
         (c0 (isel:grv "const" :imm 0)) (c1 (isel:grv "const" :imm 1)) (c2 (isel:grv "const" :imm 2))
         (u (isel:grv "input" :imm 8)) (v (isel:grv "input" :imm 9)) (w (isel:grv "input" :imm 10)))
    (declare (type u32 s c0 c1 c2 u v w))
    (dotimes (comp 4)
      (let* ((p0 (isel:grv "input-v" c0 :imm comp))
             (p1 (isel:grv "input-v" c1 :imm comp))
             (p2 (isel:grv "input-v" c2 :imm comp))
             (acc (isel:grv "fadd" (isel:grv "fadd" (isel:grv "fmul" u p0) (isel:grv "fmul" v p1)) (isel:grv "fmul" w p2))))
        (declare (type u32 p0 p1 p2 acc))
        (setq s (isel:grv "output" s acc :imm comp))))
    (dotimes (comp 4)
      (let* ((k0 (isel:grv "input-v" c0 :imm (+ 4 comp)))
             (k1 (isel:grv "input-v" c1 :imm (+ 4 comp)))
             (k2 (isel:grv "input-v" c2 :imm (+ 4 comp)))
             (acc (isel:grv "fadd" (isel:grv "fadd" (isel:grv "fmul" u k0) (isel:grv "fmul" v k1)) (isel:grv "fmul" w k2))))
        (declare (type u32 k0 k1 k2 acc))
        (setq s (isel:grv "output" s acc :imm (+ 4 comp)))))
    (isel:grv-root s)))

(defun tess-vk-build-fs ()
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

(declaim (type core:gfx *tess-vk-gfx*))
(defvar *tess-vk-gfx* (make-gfx))

(define-entry main "main" ()
  (let ((rc (present-open 64 64 2)))
    (declare (type s32 rc))
    (when (< rc 0)
      (host-write-string "SKIP: present-open") (host-newline)
      (return-from main 0))
    (let* ((p *present*)
           (img (present-target p #x1000 64 64 #x100F3))
           (g *tess-vk-gfx*))
      (declare (type u32 img))
      (when (= img 0)
        (host-write-string "FAIL: present-target") (host-newline)
        (present-close)
        (return-from main 1))
      (present-frame p)
      (tess-vk-build-vs)
      (let ((vs (tess-vk-compile-mod p (gfx-code shade-stage vertex))))
        (declare (type u64 vs))
        (tess-vk-build-tcs)
        (let ((tcs (tess-vk-compile-mod p (gfx-code shade-stage tess-control))))
          (declare (type u64 tcs))
          (tess-vk-build-tes)
          (let ((tes (tess-vk-compile-mod p (gfx-code shade-stage tess-eval))))
            (declare (type u64 tes))
            (tess-vk-build-fs)
            (let ((fs (tess-vk-compile-mod p (gfx-code shade-stage fragment)))
                  (vb-off (present-upload-block p 96)))
              (declare (type u64 fs) (type u32 vb-off))
              (when (or (= vs 0) (= tcs 0) (= tes 0) (= fs 0) (= vb-off #xFFFFFFFF))
                (host-write-string "FAIL: grvspv tess shader compile failed") (host-newline)
                (present-close)
                (return-from main 1))
              (tess-vk-put-vertex vb-off #xBF000000 #xBF000000 #x00000000 #x3F800000 #x3F800000 #x00000000 #x00000000 #x3F800000)
              (tess-vk-put-vertex (wrap 32 (+ vb-off 32)) #x3F000000 #xBF000000 #x00000000 #x3F800000 #x3F800000 #x00000000 #x00000000 #x3F800000)
              (tess-vk-put-vertex (wrap 32 (+ vb-off 64)) #x00000000 #x3F000000 #x00000000 #x3F800000 #x3F800000 #x00000000 #x00000000 #x3F800000)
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
                    (gfx-ref g program (gfx-code shade-stage tess-control) identity) tcs
                    (gfx-ref g program (gfx-code shade-stage tess-eval) identity) tes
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
                    (gfx-primitive-topology g) (gfx-code topology patch-list)
                    (gfx-ref g primitive patch-points) 3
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
                (vk-emit-draw a cb 3 1 0 0)
                (vka-reset a))
              (present-end-pass p)
              (host-vkp-read-image img 64 64 0 4)
              (present-flush p)
              (host-vkp-wait)
              (present-frame-end p 0)
              (let ((bg (host-vkp-get (* 4 (+ 2 (* 2 64))) 4))
                    (tri (host-vkp-get (* 4 (+ 32 (* 32 64))) 4)))
                (declare (type u32 bg tri))
                (host-write-string "bg=#x") (host-write-hex bg 8)
                (host-write-string " tri=#x") (host-write-hex tri 8)
                (host-newline)
                (host-vk-destroy-shader-module (pr-device p) vs 0)
                (host-vk-destroy-shader-module (pr-device p) tcs 0)
                (host-vk-destroy-shader-module (pr-device p) tes 0)
                (host-vk-destroy-shader-module (pr-device p) fs 0)
                (present-close)
                (when (or (/= bg #xFF000000) (/= tri #xFF00FF00))
                  (host-write-string "FAIL: pixel mismatch") (host-newline)))))))))
  0)
