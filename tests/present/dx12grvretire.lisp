;;;; dx12grvretire.lisp - eval/trace test for dx12grv shader ring eviction and present-close cleanup.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun build-dx12-grv-retire-vs ()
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

(defun build-dx12-grv-retire-ps ()
  "Build a grv PS forwarding varying slot 1 -> SV_Target0."
  (isel:grv-reset)
  (let* ((s  (isel:grv "state0" :imm 0))
         (c0 (isel:grv "input" :imm (+ (ash 1 2) 0)))
         (c1 (isel:grv "input" :imm (+ (ash 1 2) 1)))
         (c2 (isel:grv "input" :imm (+ (ash 1 2) 2)))
         (c3 (isel:grv "input" :imm (+ (ash 1 2) 3))))
    (declare (type u32 s c0 c1 c2 c3))
    (setq s (isel:grv "output" s c0 :imm (+ (ash 0 2) 0)))
    (setq s (isel:grv "output" s c1 :imm (+ (ash 0 2) 1)))
    (setq s (isel:grv "output" s c2 :imm (+ (ash 0 2) 2)))
    (setq s (isel:grv "output" s c3 :imm (+ (ash 0 2) 3)))
    (isel:grv-root s)))

(defun make-retire-test-gfx (img vb-off)
  "Construct a minimal valid core:gfx pipeline state targeting IMG."
  (declare (type u32 img vb-off))
  (let ((g (make-gfx)))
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
    g))

(defun run-dx12-grv-retire-test ()
  ;; Part 1: dx12grv shader ring wrap (>1024), PSO invalidation, 2-frame retire, mod-retire overflow drain, present-close
  (present-dx12-trace-reset t)
  (setq *dx12-trace* (list :start))
  (assert (= (present-open 64 64 2) 0))
  (let* ((p *present*)
         (img (present-target 64 64 (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")))
         (vb-off (present-upload 96 16))
         (g (make-retire-test-gfx img vb-off))
         (vs-len 0)
         (vs0 0)
         (ps0 0)
         (p1-made 0)
         (p1-freed 0)
         (freed0 *present-dx12-shader-freed*))
    (declare (type u32 img vb-off vs-len) (type u64 vs0 ps0 p1-made p1-freed freed0))
    (build-dx12-grv-retire-vs)
    (setq vs0 (present-dx12-bind-grv-vs g)
          vs-len (present-dx12-grv-bytes))
    (assert (> vs0 0))
    (assert (> vs-len 0))
    (build-dx12-grv-retire-ps)
    (setq ps0 (present-dx12-bind-grv-ps g))
    (assert (> ps0 0))
    ;; Zero and duplicate registrations must not allocate duplicate slots
    (present-register-shader 0 128)
    (present-register-shader vs0 vs-len)
    (assert (= (pr-shader-count p) 2))
    ;; Draw once so a cached graphics PSO references vs0/ps0
    (present-frame p)
    (present-pass-views g)
    (assert (/= (present-pipeline g) 0))
    (assert (= (pr-pipe-count p) 1))
    (assert (/= (aref (pr-pipe-handle p) 0) 0))
    (present-draw-call g 3 1 0 0 0 0 0 0)
    (present-frame-end p img)
    ;; Fill remaining 1022 slots and wrap by 2 to evict vs0 and ps0
    (let ((buf (dxm-out isel:*gd-m*)))
      (dotimes (i 1024)
        (let ((h (host-dx12p-shader-make buf vs-len)))
          (declare (type u64 h))
          (assert (/= h 0))
          (present-register-shader h vs-len)))
      (assert (= (pr-shader-count p) (+dx12p-max-shaders+)))
      (assert (= (pr-shader-next p) 2))
      (assert (= (present-shader-size p vs0) 0))
      (assert (= (present-shader-size p ps0) 0))
      (assert (= (aref (pr-pipe-handle p) 0) 0))
      (assert (= (pr-pipe-retired-count p) 1))
      (assert (= (pr-mod-retired-count p) 2))
      (assert (= (- *present-dx12-shader-freed* freed0) 0))
      ;; Advance 2 frames (host-dx12p-in-flight = 2): freed after second frame begin
      (present-frame p)
      (assert (= (pr-mod-retired-count p) 0))
      (assert (= (pr-mod-retired-prev-count p) 2))
      (assert (= (- *present-dx12-shader-freed* freed0) 0))
      (present-frame-end p img)
      (present-frame p)
      (assert (= (pr-mod-retired-prev-count p) 0))
      (assert (= (- *present-dx12-shader-freed* freed0) 2))
      (assert (not (gethash vs0 *present-dx12-shader-live*)))
      (assert (not (gethash ps0 *present-dx12-shader-live*)))
      (present-frame-end p img)
      ;; Overflow mod-retire (> 1024 evictions without present-frame) triggers present-drain-retired
      (dotimes (i 1025)
        (let ((h (host-dx12p-shader-make buf vs-len)))
          (declare (type u64 h))
          (assert (/= h 0))
          (present-register-shader h vs-len)))
      (assert (= (- *present-dx12-shader-freed* freed0) 1026))
      (assert (= (pr-mod-retired-count p) 1))
      (present-target-free img)
      (present-close)
      (assert (= (pr-shader-count p) 0))
      (assert (= (pr-shader-next p) 0))
      (assert (= (pr-mod-retired-count p) 0))
      (assert (= (pr-mod-retired-prev-count p) 0))
      (assert (= *present-dx12-shader-double-freed* 0))
      (assert (= (hash-table-count *present-dx12-shader-live*) 0))
      (assert (= *present-dx12-shader-made* *present-dx12-shader-freed*))
      (setq p1-made *present-dx12-shader-made*
            p1-freed *present-dx12-shader-freed*))

    ;; Part 2: unowned (mxdx12-style) vs owned (dx12grv-style) ownership isolation
    (present-dx12-trace-reset t)
    (setq *dx12-trace* (list :start))
    (assert (= (present-open 64 64 2) 0))
    (let* ((buf (dxm-out isel:*gd-m*))
           (u0 (host-dx12p-shader-make buf vs-len))
           (u1 (host-dx12p-shader-make buf vs-len)))
      (declare (type u64 u0 u1))
      (present-register-shader u0 vs-len nil)
      (present-register-shader u1 vs-len nil)
      (assert (= (present-shader-size p u0) vs-len))
      (assert (= (present-shader-size p u1) vs-len))
      ;; Explicit retirement (as mxdx12 does on *progs* eviction) clears pr-shader-ptr slot
      (present-retire-shader p u1)
      (assert (= (present-shader-size p u1) 0))
      (assert (= (pr-mod-retired-count p) 1))
      (assert (gethash u1 *present-dx12-shader-live*))
      ;; Ring wrap past u0 (unowned) must not retire or free u0
      (dotimes (i 1025)
        (let ((h (host-dx12p-shader-make buf vs-len)))
          (declare (type u64 h))
          (assert (/= h 0))
          (present-register-shader h vs-len)))
      (assert (gethash u0 *present-dx12-shader-live*))
      ;; present-close frees owned shaders and retired u1, leaving unowned u0 for owner (mx-dx12-gpu-close)
      (present-close)
      (assert (gethash u0 *present-dx12-shader-live*))
      (assert (= (hash-table-count *present-dx12-shader-live*) 1))
      (assert (= *present-dx12-shader-double-freed* 0))
      (host-dx12p-shader-free u0)
      (assert (= (hash-table-count *present-dx12-shader-live*) 0))
      (assert (= *present-dx12-shader-double-freed* 0))
      (assert (= *present-dx12-shader-made* *present-dx12-shader-freed*))
      (format t "PASS: present_dx12_grv_shader_retire part1=~D/~D part2=~D/~D live=~D dbl=~D~%"
              p1-made p1-freed *present-dx12-shader-made* *present-dx12-shader-freed*
              (hash-table-count *present-dx12-shader-live*) *present-dx12-shader-double-freed*))))

(run-dx12-grv-retire-test)
