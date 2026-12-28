;;;; dx12trace.lisp - eval/trace test for the dedicated Direct3D 12 presenter.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun dx12-write-f32-u32 (off val)
  (declare (type u32 off val))
  (present-put32 off val))

(defun run-dx12-trace-test ()
  (present-dx12-trace-reset t)
  (setq *dx12-trace* (list :start))
  (let* ((rc (present-open 64 64 2))
         (p *present*))
    (present-video-mode 64 64 16 9)
    (let* ((img (present-target 64 64 (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")))
           (g (make-gfx))
           (vb-off (present-upload 96 16)))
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
      (present-frame p)
      (present-clear-images img 0 0.0 0.0 0.5 1.0 1.0 0 0 0 64 64 1)
      (present-pass-views g)
      (present-pipeline g)
      (present-draw-call g 3 1 0 0 0 0 0 0)
      ;; a masked clear is a draw with a pipeline of its own; the next draw has to bind G's again
      (present-clear-masked img 0.0 1.0 0.0 0.0 #x2 0 0 64 64)
      ;; a draw with indices by the call's word alone: G's draw kind is still "direct", and the index buffer has to be set
      (setf (gfx-index-buffer g) (present-upload-gpu-va (present-upload 6 4))
            (gfx-index-size g) 6
            (gfx-index-type g) (gfx-code index-type uint16))
      (present-draw-call g 0 1 0 0 1 3 0 0)
      (present-frame-end p img)
      (present-target-free img)
      (present-close)
      ;; Mocked DX12 slot-exhaustion retry in present-dx12-alloc-tex-image: skips pinned & active slot, evicts LRU victim
      (texcache-reset)
      (let* ((s0 (texcache-find #x210000 #x18116 32 32 1 1 10 2 128 4096))
             (s1 (texcache-find #x220000 #x18116 32 32 1 1 10 2 128 4096))
             (s2 (texcache-find #x230000 #x18116 32 32 1 1 10 2 128 4096))
             (orig-tex (symbol-function 'host-dx12p-texture))
             (orig-free (symbol-function 'host-dx12p-image-free))
             (calls 0)
             (freed 0))
        (texcache-set-image s0 601)
        (texcache-set-image s1 602)
        (texcache-pin-reset)
        (texcache-pin-image 601)
        (unwind-protect
            (progn
              (setf (symbol-function 'host-dx12p-texture)
                    (lambda (w h d ly lv f fl)
                      (declare (ignore w h d ly lv f fl))
                      (setq calls (+ calls 1))
                      (if (= calls 1) 0 888)))
              (setf (symbol-function 'host-dx12p-image-free)
                    (lambda (im) (setq freed im) nil))
              (let ((got (present-dx12-alloc-tex-image s2 32 32 1 1 1 28 0)))
                (unless (and (= got 888) (= calls 2) (= freed 602)
                             (= (texcache-image s0) 601)
                             (= (texcache-image s1) 0))
                  (error "dx12trace: DX12 slot-exhaustion retry failed (got=~D calls=~D freed=~D s0=~D s1=~D)"
                         got calls freed (texcache-image s0) (texcache-image s1)))))
          (setf (symbol-function 'host-dx12p-texture) orig-tex
                (symbol-function 'host-dx12p-image-free) orig-free)
          (texcache-pin-reset)))
      (present-dx12-bump-image-gen 3000)
      (format t "open=~D vs-ok=~D ps-ok=~D frames=~D draws=~D max-img=~D sampled=~D gen3000=~D~%"
              rc
              (if (> (pr-vs-len p) 100) 1 0)
              (if (> (pr-ps-len p) 100) 1 0)
              (pr-frames p)
              (pr-draws p)
              (present-max-images)
              (length (pr-sampled p))
              (present-dx12-image-gen 3000))
      (dolist (e (reverse (butlast *present-dx12-trace*)))
        (format t "dx12p: ~{~S~^ ~}~%" e))
      (dolist (e (reverse (butlast *dx12-trace*)))
        (format t "dx12: ~A~%" (car e))))))

;; the stand-in host gives every pipeline the number 1, and one bound in another's place would not show: each gets its own here
(let ((make (symbol-function 'host-dx12-create-graphics-pipeline-state)) (n 0))
  (setf (symbol-function 'host-dx12-create-graphics-pipeline-state)
        (lambda (device desc) (funcall make device desc) (incf n))))
(run-dx12-trace-test)
