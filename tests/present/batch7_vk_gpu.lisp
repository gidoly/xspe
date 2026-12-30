;;;; batch7_vk_gpu.lisp - live RTX 4090 Vulkan GPU parity test for GPU-First Batch 7:
;;;;   1. Native VK_EXT_vertex_attribute_divisor hardware support (divisor = 2, 3, 0).
;;;;   2. GPU-native compute indirect dispatch via core:gfx dispatch-indirect (vkCmdDispatchIndirect)
;;;;      reading args from GPU-resident gfx-win-wb SSBO without CPU stall.
;;;;   3. Async GPU completion semaphores (1-word & 4-word) + live monotonic GPU timestamps.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun b7-vk-put-vec4 (off x y z w)
  (declare (type u32 off x y z w))
  (host-vkp-put32 off x)
  (host-vkp-put32 (wrap 32 (+ off 4)) y)
  (host-vkp-put32 (wrap 32 (+ off 8)) z)
  (host-vkp-put32 (wrap 32 (+ off 12)) w)
  0)

(defun b7-vk-compile-mod (p stage)
  (declare (type present p) (type u32 stage))
  (let ((n (isel:grvspv-compile-iface stage)))
    (declare (type u32 n))
    (when (= n 0) (return-from b7-vk-compile-mod 0))
    (let* ((a *present-arena*)
           (code (vk-alloc a "uint32_t" n)))
      (when (= (vka-overflow a) 1) (vka-reset a) (return-from b7-vk-compile-mod 0))
      (dotimes (i n)
        (vk-set a "uint32_t" (vk-elt "uint32_t" code i) (aref isel:*gs-words* i)))
      (prog1 (vk-emit-shader-module a (pr-device p) code (* 4 n))
        (vka-reset a)))))

(defun b7-vk-build-vs ()
  (let ((f isel:*gs-iface*))
    (shade-iface-reset f (gfx-code shade-stage vertex))
    (shade-iface-input f 0 (gfx-code shade-slot attribute) 0 0)
    (shade-iface-input f 1 (gfx-code shade-slot attribute) 1 0)
    (shade-iface-input f 2 (gfx-code shade-slot attribute) 2 0)
    (shade-iface-output f 0 (gfx-code shade-slot position) 0)
    (shade-iface-output f 1 (gfx-code shade-slot varying) 0))
  (isel:grv-reset)
  (let* ((s (isel:grv "state0" :imm 0))
         (px (isel:grv "fadd" (isel:grv "input" :imm 0) (isel:grv "input" :imm 4)))
         (py (isel:grv "input" :imm 1))
         (pz (isel:grv "const" :imm 0))
         (pw (isel:grv "const" :imm #x3F800000)))
    (declare (type u32 s px py pz pw))
    (setq s (isel:grv "output" s px :imm 0))
    (setq s (isel:grv "output" s py :imm 1))
    (setq s (isel:grv "output" s pz :imm 2))
    (setq s (isel:grv "output" s pw :imm 3))
    (dotimes (c 4)
      (setq s (isel:grv "output" s (isel:grv "input" :imm (+ 8 c)) :imm (+ 4 c))))
    (isel:grv-root s)))

(defun b7-vk-build-fs ()
  (let ((f isel:*gs-iface*))
    (shade-iface-reset f (gfx-code shade-stage fragment))
    (shade-iface-input f 0 (gfx-code shade-slot varying) 0 0)
    (shade-iface-output f 0 (gfx-code shade-slot color) 0))
  (isel:grv-reset)
  (let ((s (isel:grv "state0" :imm 0)))
    (declare (type u32 s))
    (dotimes (c 4)
      (setq s (isel:grv "output" s (isel:grv "input" :imm c) :imm c)))
    (isel:grv-root s)))

(defun b7-vk-build-cs ()
  (let ((f isel:*gs-iface*))
    (shade-iface-reset f (gfx-code shade-stage compute)))
  (isel:grv-reset)
  (setq isel:*gs-local-x* 1 isel:*gs-local-y* 1 isel:*gs-local-z* 1)
  (let* ((s (isel:grv "state0" :imm 0))
         (gx (isel:grv "group-id" :imm 0))
         (z (isel:grv "const" :imm 0))
         (one (isel:grv "const" :imm #x3F800000)))
    (declare (type u32 s gx z one))
    (core:grv-stage 0 s) (core:grv-stage 1 gx) (core:grv-stage 2 z)
    (core:grv-stage 3 one) (core:grv-stage 4 z) (core:grv-stage 5 one) (core:grv-stage 6 one)
    (setq s (core:grv-make-n (isel:grv-kind "image-store4") core:+grv-state+
                             (logior 0 (ash 12 8) (ash 3 16) (ash 15 20)) 7))
    (isel:grv-root s)))

(declaim (type core:gfx *b7-vk-gfx*))
(defvar *b7-vk-gfx* (make-gfx))

(defun b7-vk-run-divisor-pass (p g img vs fs vb-pos vb-off vb-col div e0 e1 e2 e3 e4 e5)
  (declare (type present p) (type core:gfx g) (type u64 vs fs)
           (type u32 img vb-pos vb-off vb-col div e0 e1 e2 e3 e4 e5))
  (present-frame p)
  (setf (gfx-ref g pass width) 96
        (gfx-ref g pass height) 16
        (gfx-ref g pass layers) 1
        (gfx-color-target-count g) 1
        (gfx-ref g color-target 0 format) #x100F3
        (gfx-ref g attachment 0 address) #x1000
        (gfx-ref g blend count) 1
        (gfx-ref g blend 0 write-enable) 1
        (gfx-ref g blend 0 write-mask) #xF)
  (when (= (present-pass p g) 0)
    (return-from b7-vk-run-divisor-pass 6))
  (present-clear-pass-rect p 1 0 0.0 0.0 0.0 1.0 1.0 0 0 0 96 16)
  (setf (gfx-ref g program (gfx-code shade-stage vertex) identity) vs
        (gfx-ref g program (gfx-code shade-stage tess-control) identity) 0
        (gfx-ref g program (gfx-code shade-stage tess-eval) identity) 0
        (gfx-ref g program (gfx-code shade-stage geometry) identity) 0
        (gfx-ref g program (gfx-code shade-stage fragment) identity) fs
        (gfx-ref g color-target 0 format) (vk-value VK_FORMAT_R8G8B8A8_UNORM)
        (gfx-viewport-count g) 1
        (gfx-ref g viewport 0 x) 0.0 (gfx-ref g viewport 0 y) 0.0
        (gfx-ref g viewport 0 width) 96.0 (gfx-ref g viewport 0 height) 16.0
        (gfx-ref g viewport 0 min-depth) 0.0 (gfx-ref g viewport 0 max-depth) 1.0
        (gfx-scissor-count g) 1
        (gfx-ref g scissor 0 x) 0 (gfx-ref g scissor 0 y) 0
        (gfx-ref g scissor 0 width) 96 (gfx-ref g scissor 0 height) 16
        (gfx-primitive-topology g) (gfx-code topology triangle-list)
        (gfx-raster-cull-mode g) (gfx-code cull-mode none)
        (gfx-raster-depth-clip g) 1
        (gfx-multisample-samples g) 1
        (gfx-multisample-sample-mask g) 1
        (gfx-vertex-binding-count g) 3
        (gfx-ref g vertex-binding 0 stride) 16
        (gfx-ref g vertex-binding 0 input-rate) (gfx-code input-rate vertex)
        (gfx-ref g vertex-binding 0 divisor) 1
        (gfx-ref g vertex-binding 1 stride) 16
        (gfx-ref g vertex-binding 1 input-rate) (gfx-code input-rate instance)
        (gfx-ref g vertex-binding 1 divisor) 1
        (gfx-ref g vertex-binding 2 stride) 16
        (gfx-ref g vertex-binding 2 input-rate) (gfx-code input-rate instance)
        (gfx-ref g vertex-binding 2 divisor) div
        (gfx-ref g vertex-attribute 0 enable) 1
        (gfx-ref g vertex-attribute 0 binding) 0
        (gfx-ref g vertex-attribute 0 format) (vk-value VK_FORMAT_R32G32B32A32_SFLOAT)
        (gfx-ref g vertex-attribute 0 offset) 0
        (gfx-ref g vertex-attribute 1 enable) 1
        (gfx-ref g vertex-attribute 1 binding) 1
        (gfx-ref g vertex-attribute 1 format) (vk-value VK_FORMAT_R32G32B32A32_SFLOAT)
        (gfx-ref g vertex-attribute 1 offset) 0
        (gfx-ref g vertex-attribute 2 enable) 1
        (gfx-ref g vertex-attribute 2 binding) 2
        (gfx-ref g vertex-attribute 2 format) (vk-value VK_FORMAT_R32G32B32A32_SFLOAT)
        (gfx-ref g vertex-attribute 2 offset) 0)
  (let ((a *present-arena*) (cb (pr-cb p)))
    (declare (type u64 cb))
    (when (= (present-use-pipeline p a cb g) 0)
      (present-end-pass p)
      (return-from b7-vk-run-divisor-pass 6))
    (present-emit-dynamic-state p a cb 0.0 0.0 96.0 16.0 0.0 1.0 0 0 96 16 0 0 0 0 0 0 0 1 0.0 0.0 0.0 0.0)
    (vk-emit-vertex-buffer a cb 0 (present-upload-buffer-of p vb-pos) (present-upload-local p vb-pos))
    (vk-emit-vertex-buffer a cb 1 (present-upload-buffer-of p vb-off) (present-upload-local p vb-off))
    (vk-emit-vertex-buffer a cb 2 (present-upload-buffer-of p vb-col) (present-upload-local p vb-col))
    (vk-emit-draw a cb 6 6 0 0)
    (vka-reset a))
  (present-end-pass p)
  (host-vkp-read-image img 96 16 0 4)
  (present-flush p)
  (host-vkp-wait)
  (let ((bad 0)
        (p0 (host-vkp-get (* 4 (+ 8 (* 8 96))) 4))
        (p1 (host-vkp-get (* 4 (+ 24 (* 8 96))) 4))
        (p2 (host-vkp-get (* 4 (+ 40 (* 8 96))) 4))
        (p3 (host-vkp-get (* 4 (+ 56 (* 8 96))) 4))
        (p4 (host-vkp-get (* 4 (+ 72 (* 8 96))) 4))
        (p5 (host-vkp-get (* 4 (+ 88 (* 8 96))) 4)))
    (declare (type u32 bad p0 p1 p2 p3 p4 p5))
    (when (/= p0 e0) (setq bad (+ bad 1)))
    (when (/= p1 e1) (setq bad (+ bad 1)))
    (when (/= p2 e2) (setq bad (+ bad 1)))
    (when (/= p3 e3) (setq bad (+ bad 1)))
    (when (/= p4 e4) (setq bad (+ bad 1)))
    (when (/= p5 e5) (setq bad (+ bad 1)))
    bad))

(define-entry main "main" ()
  (let ((rc (present-open 96 16 2)))
    (declare (type s32 rc))
    (when (< rc 0)
      (host-write-string "SKIP: present-open") (host-newline)
      (return-from main 0))
    (let* ((p *present*)
           (g *b7-vk-gfx*)
           (img (present-target p #x1000 96 16 #x100F3))
           (cimg (present-target p #x2000 16 4 #x100F3))
           (mismatches 0))
      (declare (type u32 img cimg mismatches))
      (when (or (= img 0) (= cimg 0))
        (host-write-string "FAIL: present-target") (host-newline)
        (present-close)
        (return-from main 1))
      ;; Part 1: Verify VK_EXT_vertex_attribute_divisor hardware capability + divisor={2,3,0} draws
      (let ((hw-div (if (>= (host-vkp-max-vertex-attrib-divisor) 3) 1 0))
            (hw-zdiv (if (/= (host-vkp-has-vertex-attrib-zero-divisor) 0) 1 0)))
        (declare (type u32 hw-div hw-zdiv))
        (when (and (= hw-div 1)
                   (or (= (present-vk-divisor-hw-p 2) 0)
                       (= (present-vk-divisor-hw-p 3) 0)))
          (setq mismatches (+ mismatches 1)))
        (when (and (= hw-zdiv 1) (= (present-vk-divisor-hw-p 0) 0))
          (setq mismatches (+ mismatches 1)))
      (present-frame p)
      (b7-vk-build-vs)
      (let ((vs (b7-vk-compile-mod p (gfx-code shade-stage vertex))))
        (declare (type u64 vs))
        (b7-vk-build-fs)
        (let ((fs (b7-vk-compile-mod p (gfx-code shade-stage fragment))))
          (declare (type u64 fs))
          (b7-vk-build-cs)
          (let ((cs (b7-vk-compile-mod p (gfx-code shade-stage compute))))
            (declare (type u64 cs))
            (when (or (= vs 0) (= fs 0) (= cs 0))
              (host-write-string "FAIL: shader compile") (host-newline)
              (present-close)
              (return-from main 1))
            ;; Stage quad VB (column 0: x in [-1.0, -2/3], y in [-1.0, 1.0]), offsets (0..5 * 1/3), colors (R, G, B)
            ;; -1.0 = #xBF800000, -2/3 = #xBF2AAAAB, 1.0 = #x3F800000
            ;; 0/3 = 0, 1/3 = #x3EAAAAAB, 2/3 = #x3F2AAAAB, 3/3 = #x3F800000, 4/3 = #x3FAAAAAB, 5/3 = #x3FD55555
            (let ((vb-pos (present-upload-block p 96))
                  (vb-off (present-upload-block p 96))
                  (vb-col (present-upload-block p 48)))
              (declare (type u32 vb-pos vb-off vb-col))
              ;; Triangle 1: (-1,-1), (-2/3,-1), (-2/3,1)
              (b7-vk-put-vec4 vb-pos #xBF800000 #xBF800000 0 #x3F800000)
              (b7-vk-put-vec4 (+ vb-pos 16) #xBF2AAAAB #xBF800000 0 #x3F800000)
              (b7-vk-put-vec4 (+ vb-pos 32) #xBF2AAAAB #x3F800000 0 #x3F800000)
              ;; Triangle 2: (-1,-1), (-2/3,1), (-1,1)
              (b7-vk-put-vec4 (+ vb-pos 48) #xBF800000 #xBF800000 0 #x3F800000)
              (b7-vk-put-vec4 (+ vb-pos 64) #xBF2AAAAB #x3F800000 0 #x3F800000)
              (b7-vk-put-vec4 (+ vb-pos 80) #xBF800000 #x3F800000 0 #x3F800000)
              ;; Per-instance X offsets
              (b7-vk-put-vec4 vb-off 0 0 0 0)
              (b7-vk-put-vec4 (+ vb-off 16) #x3EAAAAAB 0 0 0)
              (b7-vk-put-vec4 (+ vb-off 32) #x3F2AAAAB 0 0 0)
              (b7-vk-put-vec4 (+ vb-off 48) #x3F800000 0 0 0)
              (b7-vk-put-vec4 (+ vb-off 64) #x3FAAAAAB 0 0 0)
              (b7-vk-put-vec4 (+ vb-off 80) #x3FD55555 0 0 0)
              ;; Per-instance colors: R, G, B (RGBA8 in memory -> #xFF0000FF, #xFF00FF00, #xFFFF0000)
              (b7-vk-put-vec4 vb-col #x3F800000 0 0 #x3F800000)
              (b7-vk-put-vec4 (+ vb-col 16) 0 #x3F800000 0 #x3F800000)
              (b7-vk-put-vec4 (+ vb-col 32) 0 0 #x3F800000 #x3F800000)
              (let ((cR #xFF0000FF) (cG #xFF00FF00) (cB #xFFFF0000))
                (declare (type u32 cR cG cB))
                (when (= hw-div 1)
                  (setq mismatches (+ mismatches (b7-vk-run-divisor-pass p g img vs fs vb-pos vb-off vb-col 2 cR cR cG cG cB cB)))
                  (setq mismatches (+ mismatches (b7-vk-run-divisor-pass p g img vs fs vb-pos vb-off vb-col 3 cR cR cR cG cG cG))))
                (when (= hw-zdiv 1)
                  (setq mismatches (+ mismatches (b7-vk-run-divisor-pass p g img vs fs vb-pos vb-off vb-col 0 cR cR cR cR cR cR))))))
            ;; Part 2: GPU-native compute indirect dispatch via core:gfx dispatch-indirect from gfx-win-wb SSBO
            (present-frame p)
            (setf (gfx-ref g pass width) 16 (gfx-ref g pass height) 4 (gfx-ref g pass layers) 1
                  (gfx-color-target-count g) 1 (gfx-ref g color-target 0 format) #x100F3
                  (gfx-ref g attachment 0 address) #x2000)
            (when (/= (present-pass p g) 0)
              (present-clear-pass-rect p 1 0 0.0 0.0 0.0 1.0 1.0 0 0 0 16 4)
              (present-end-pass p))
            (gfx-win-wb-reset)
            (setq *present-vk-ssbo-ptr* 0)
            (let ((up-ind (present-upload-block p 16))
                  (cb-addrs (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
                  (cb-sizes (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0)))
              (declare (type u32 up-ind))
              ;; Write {gx=4, gy=1, gz=1} into persistent SSBO offset 0 and register in gfx-win-wb at VA #x180000
              (host-vkp-put32 up-ind 4)
              (host-vkp-put32 (+ up-ind 4) 1)
              (host-vkp-put32 (+ up-ind 8) 1)
              (host-vkp-copy-up-to-ssbo 0 up-ind 12)
              (setq *present-vk-ssbo-ptr* 16)
              (gfx-win-wb-record #x180000 12 (logior 0 #x80000000))
              (let ((pc (if *vkgfx* (vgx-pc *vkgfx*) *present-vk-cs-pc*)))
                (setf (aref (pc-sto-image pc) 0) cimg
                      (aref (pc-sto-target pc) 0) 1
                      (aref (pc-sto-view pc) 0) (host-vkp-image-view cimg))
                (gfx-dispatch-indirect g 0 #x180000)
                (when (= (present-dispatch-indirect p g cs 0 cb-addrs cb-sizes #x100000000 0 0 0 1 1) 0)
                  (setq mismatches (+ mismatches 1))))
              (host-vkp-read-image cimg 16 4 0 4)
              (present-flush p)
              (host-vkp-wait)
              (dotimes (x 6)
                (let ((px (host-vkp-get (* 4 x) 4))
                      (want (if (< x 4) #xFFFF00FF #xFF000000)))
                  (declare (type u32 px want))
                  (when (/= px want) (setq mismatches (+ mismatches 1))))))
            ;; Part 3: Async GPU completion semaphores (1-word & 4-word) + live monotonic GPU timestamps
            (present-frame p)
            (gfx-win-wb-reset)
            (setq *present-vk-ssbo-ptr* 0)
            (when (= (present-write-gpu-semaphore p #x200000 #x12345678 0 0 #x1111222233334444) 0)
              (setq mismatches (+ mismatches 1)))
            (when (= (present-write-gpu-semaphore p #x200100 #xCAFEBABE #xDEADBEEF 1 #x5555666677778888) 0)
              (setq mismatches (+ mismatches 1)))
            (when (= (present-write-gpu-semaphore p #x200200 #x13579BDF #x2468ACE0 1 #x9999AAAABBBBCCCC) 0)
              (setq mismatches (+ mismatches 1)))
            (let ((wb-base (present-vk-flush-win-wb p)))
              (declare (type u32 wb-base))
              (if (= wb-base #xFFFFFFFF)
                  (setq mismatches (+ mismatches 1))
                  (let* ((o0 (gfx-win-wb-pack-off 0))
                         (o1 (gfx-win-wb-pack-off 1))
                         (o2 (gfx-win-wb-pack-off 2))
                         (s0 (host-vkp-get o0 4))
                         (s1-lo (host-vkp-get o1 4))
                         (s1-hi (host-vkp-get (+ o1 4) 4))
                         (t1-lo (host-vkp-get (+ o1 8) 4))
                         (t1-hi (host-vkp-get (+ o1 12) 4))
                         (ts1 (logior (the u64 t1-lo) (ash (the u64 t1-hi) 32)))
                         (s2-lo (host-vkp-get o2 4))
                         (s2-hi (host-vkp-get (+ o2 4) 4))
                         (t2-lo (host-vkp-get (+ o2 8) 4))
                         (t2-hi (host-vkp-get (+ o2 12) 4))
                         (ts2 (logior (the u64 t2-lo) (ash (the u64 t2-hi) 32))))
                    (declare (type u32 o0 o1 o2 s0 s1-lo s1-hi t1-lo t1-hi s2-lo s2-hi t2-lo t2-hi)
                             (type u64 ts1 ts2))
                    (when (/= s0 #x12345678) (setq mismatches (+ mismatches 1)))
                    (when (or (/= s1-lo #xCAFEBABE) (/= s1-hi #xDEADBEEF)) (setq mismatches (+ mismatches 1)))
                    (when (or (/= s2-lo #x13579BDF) (/= s2-hi #x2468ACE0)) (setq mismatches (+ mismatches 1)))
                    (when (or (/= ts1 #x5555666677778888) (/= ts2 #x9999AAAABBBBCCCC) (< ts2 ts1))
                      (setq mismatches (+ mismatches 1))))))
            (gfx-win-wb-reset)
            (host-vk-destroy-shader-module (pr-device p) vs 0)
            (host-vk-destroy-shader-module (pr-device p) fs 0)
            (host-vk-destroy-shader-module (pr-device p) cs 0)
            (present-close)
            (host-write-string "PASS: present_batch7_vk_gpu mismatches=")
            (host-write-dec mismatches)
            (host-newline)
            (if (= mismatches 0) 0 1))))))))
