;;;; dx12gpu.lisp - live RTX 4090 GPU test for the dedicated Direct3D 12 presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun dx12-put-vertex (off x y z w r g b a)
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

(declaim (type core:gfx *dx12-gpu-gfx*))
(defvar *dx12-gpu-gfx* (make-gfx))

(define-entry main "main" ()
  (let ((rc (present-open 64 64 2)))
    (declare (type s32 rc))
    (when (< rc 0)
      (host-write-string "FAIL: present-open") (host-newline)
      (return-from main 1))
    (let* ((p *present*)
           (img (present-target 64 64 (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")))
           (g *dx12-gpu-gfx*))
      (declare (type u32 img))
      (when (= img 0)
        (host-write-string "FAIL: present-target") (host-newline)
        (present-close)
        (return-from main 1))
      (present-frame p)
      (let ((vb-off (present-upload 96 16)))
        (declare (type u32 vb-off))
        ;; Red triangle: (-0.5,-0.5), (0.5,-0.5), (0.0,0.5) -> covers (32,32), leaves (2,2) blue clear
        (dx12-put-vertex vb-off #xBF000000 #xBF000000 #x00000000 #x3F800000 #x3F800000 #x00000000 #x00000000 #x3F800000)
        (dx12-put-vertex (wrap 32 (+ vb-off 32)) #x3F000000 #xBF000000 #x00000000 #x3F800000 #x3F800000 #x00000000 #x00000000 #x3F800000)
        (dx12-put-vertex (wrap 32 (+ vb-off 64)) #x00000000 #x3F000000 #x00000000 #x3F800000 #x3F800000 #x00000000 #x00000000 #x3F800000)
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
        ;; Clear to black (0, 0, 0, 1) matching default optimizedClearValue -> #x000000FF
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
          (when (or (/= end-rc 0) (/= errs 0) (/= bg #x000000FF) (/= tri #xFF0000FF))
            (host-write-string "FAIL: pixel/debug mismatch") (host-newline)))
        ;; Frame 2: verify stage-arena isolation, masked colour clear (R+B and subrect G),
        ;; automatic PSO rebind in present-draw after clear PSO, and index-buffer+offset fallback.
        (dx12a-init (present-shader-stage-arena))
        (dx12a-alloc (present-shader-stage-arena) 256 16)
        (present-frame p)
        (let ((vb2-off (present-upload 96 16))
              (ib-off (present-upload 32 16)))
          (declare (type u32 vb2-off ib-off))
          ;; Blue triangle (-0.25..0.25) covering (32,32), indexed via buffer+offset (+16).
          (dx12-put-vertex vb2-off #xBE800000 #xBE800000 #x00000000 #x3F800000 #x00000000 #x00000000 #x3F800000 #x3F800000)
          (dx12-put-vertex (wrap 32 (+ vb2-off 32)) #x3E800000 #xBE800000 #x00000000 #x3F800000 #x00000000 #x00000000 #x3F800000 #x3F800000)
          (dx12-put-vertex (wrap 32 (+ vb2-off 64)) #x00000000 #x3E800000 #x00000000 #x3F800000 #x00000000 #x00000000 #x3F800000 #x3F800000)
          (present-put16 (wrap 32 (+ ib-off 16)) 0)
          (present-put16 (wrap 32 (+ ib-off 18)) 1)
          (present-put16 (wrap 32 (+ ib-off 20)) 2)
          (present-clear-images img 0 0.0 0.0 0.0 1.0 1.0 0 0 0 64 64 1)
          (present-clear-masked img 0.0 1.0 0.0 0.0 #x2 0 0 64 64)
          (present-clear-masked img 1.0 0.0 1.0 0.0 #x5 0 0 64 64)
          (present-clear-masked img 0.0 0.0 0.0 0.0 #x2 16 16 16 16)
          (setf (gfx-ref g vertex-buffer 0 address) (present-upload-gpu-va vb2-off)
                (gfx-ref g vertex-buffer 0 size) 96
                (gfx-index-address g) 0
                (gfx-index-buffer g) (present-upload-gpu-va ib-off)
                (gfx-index-offset g) 16
                (gfx-index-size g) 32
                (gfx-index-type g) (gfx-code index-type uint16))
          (present-pass-views g)
          (present-draw-call g 0 1 0 0 1 3 0 0)
          (let ((end2 (present-frame-end p img))
                (errs2 (present-debug-errors))
                (bg2 (present-pixel 2 2))
                (sub2 (present-pixel 18 18))
                (idx2 (present-pixel 32 32))
                (ar-used (dx12a-ptr (pr-arena p))))
            (declare (type s32 end2 errs2) (type u32 bg2 sub2 idx2 ar-used))
            (host-write-string "end2=") (host-write-dec end2)
            (host-write-string " errs2=") (host-write-dec errs2)
            (host-write-string " masked=#x") (host-write-hex bg2 8)
            (host-write-string " sub=#x") (host-write-hex sub2 8)
            (host-write-string " idx=#x") (host-write-hex idx2 8)
            (host-write-string " arena=") (host-write-dec ar-used)
            (host-newline)
            ;; Frame 3: verify zero-copy NT shared handle export/import (CreateSharedHandle/OpenSharedHandle).
            (let* ((fmt (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM"))
                   (sh-img (present-target-shared 64 64 fmt))
                   (nt-h (present-target-export-handle sh-img))
                   (imp-img (present-target-import-handle nt-h 64 64 fmt))
                   (close-rc (present-handle-close nt-h)))
              (declare (type u32 fmt sh-img imp-img) (type u64 nt-h) (type s32 close-rc))
              (present-frame p)
              (present-clear-images sh-img 0 0.0 0.0 0.0 1.0 1.0 0 0 0 64 64 1)
              (present-clear-masked sh-img 0.0 1.0 0.0 0.0 #x2 0 0 64 64)
              (present-target-use sh-img 6)
              (present-flush p)
              (present-frame p)
              (let ((end3 (present-frame-end p imp-img))
                    (errs3 (present-debug-errors))
                    (sh-px (present-pixel 16 16)))
                (declare (type s32 end3 errs3) (type u32 sh-px))
                (host-write-string "end3=") (host-write-dec end3)
                (host-write-string " errs3=") (host-write-dec errs3)
                (host-write-string " close=") (host-write-dec close-rc)
                (host-write-string " shared=#x") (host-write-hex sh-px 8)
                (host-newline)
                (present-target-free imp-img)
                (present-target-free sh-img)
                (when (or (= sh-img 0) (= nt-h 0) (= imp-img 0) (/= close-rc 0)
                          (/= end3 0) (/= errs3 0) (/= sh-px #x00FF00FF))
                  (host-write-string "FAIL: shared handle mismatch") (host-newline))))
            ;; Frame 4: verify direct-submit sync readback + persistent-mapped wb_staging (silent on pass).
            (present-frame p)
            (let ((rc-rb (host-dx12p-read-image-rect img 2 2 1 1 0 4 0)))
              (declare (type s32 rc-rb))
              (present-flush p)
              (present-wait)
              (let ((rb-px (host-dx12p-get 0 4))
                    (errs4 (present-debug-errors)))
                (declare (type u32 rb-px) (type s32 errs4))
                (when (or (/= rc-rb 0) (/= rb-px #xFFFFFFFF) (/= errs4 0))
                  (host-write-string "FAIL: sync readback mismatch") (host-newline))))
            ;; Frame 5: verify D3D12 occlusion queries (visible draw > 0, non-overlapping scissor draw == 0, 0 debug errors).
            (present-frame p)
            (let ((vb5-off (present-upload 96 16))
                  (ib5-off (present-upload 32 16)))
              (declare (type u32 vb5-off ib5-off))
              (dx12-put-vertex vb5-off #xBE800000 #xBE800000 #x00000000 #x3F800000 #x00000000 #x00000000 #x3F800000 #x3F800000)
              (dx12-put-vertex (wrap 32 (+ vb5-off 32)) #x3E800000 #xBE800000 #x00000000 #x3F800000 #x00000000 #x00000000 #x3F800000 #x3F800000)
              (dx12-put-vertex (wrap 32 (+ vb5-off 64)) #x00000000 #x3E800000 #x00000000 #x3F800000 #x00000000 #x00000000 #x3F800000 #x3F800000)
              (present-put16 ib5-off 0)
              (present-put16 (wrap 32 (+ ib5-off 2)) 1)
              (present-put16 (wrap 32 (+ ib5-off 4)) 2)
              (setf (gfx-ref g vertex-buffer 0 address) (present-upload-gpu-va vb5-off)
                    (gfx-ref g vertex-buffer 0 size) 96
                    (gfx-index-address g) 0
                    (gfx-index-buffer g) (present-upload-gpu-va ib5-off)
                    (gfx-index-offset g) 0
                    (gfx-index-size g) 32
                    (gfx-index-type g) (gfx-code index-type uint16)
                    (gfx-ref g scissor 0 x) 0 (gfx-ref g scissor 0 y) 0
                    (gfx-ref g scissor 0 width) 64 (gfx-ref g scissor 0 height) 64)
              (present-pass-views g)
              (present-query-clear)
              (let ((qroom (present-query-room)))
                (declare (type u32 qroom))
                (setf (pr-zpass-count p) 1)
                (present-draw-call g 0 1 0 0 1 3 0 0)
                (let ((m-vis (present-query-mark)))
                  (declare (type u32 m-vis))
                  (present-query-clear)
                  (setf (gfx-ref g scissor 0 x) 0 (gfx-ref g scissor 0 y) 0
                        (gfx-ref g scissor 0 width) 1 (gfx-ref g scissor 0 height) 1)
                  (present-draw-call g 0 1 0 0 1 3 0 0)
                  (setf (pr-zpass-count p) 0)
                  (let ((m-cull (present-query-mark)))
                    (declare (type u32 m-cull))
                    (present-flush p)
                    (present-gpu-wait)
                    (let ((c-vis (present-query-mark-read m-vis))
                          (c-cull (present-query-mark-read m-cull))
                          (c-cur (present-query-count))
                          (errs5 (present-debug-errors)))
                      (declare (type u64 c-vis c-cull c-cur) (type s32 errs5))
                      (present-query-marks-reset)
                      (when (or (= qroom 0) (= m-vis 0) (= m-cull 0)
                                (= c-vis 0) (/= c-cull 0) (/= c-cur 0) (/= errs5 0))
                        (host-write-string "FAIL: occlusion query mismatch qroom=") (host-write-dec qroom)
                        (host-write-string " m-vis=") (host-write-dec m-vis)
                        (host-write-string " m-cull=") (host-write-dec m-cull)
                        (host-write-string " c-vis=") (host-write-dec (wrap 32 c-vis))
                        (host-write-string " c-cull=") (host-write-dec (wrap 32 c-cull))
                        (host-write-string " c-cur=") (host-write-dec (wrap 32 c-cur))
                        (host-write-string " errs5=") (host-write-dec errs5) (host-newline)))))))
            (present-target-free img)
            (present-close)
            (when (or (/= end2 0) (/= errs2 0) (/= bg2 #xFFFFFFFF) (/= sub2 #xFF00FFFF)
                      (/= idx2 #x0000FFFF) (/= ar-used 0))
              (host-write-string "FAIL: frame2 mismatch") (host-newline)))))))
  0)
