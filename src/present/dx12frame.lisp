;;;; dx12frame.lisp - dedicated Direct3D 12 presenter frames, targets, pipelines and draws.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Matches the shared :present surface (src/present/README.md) for XSPE_GPU=dx12.
;;;; Records Direct3D 12 commands through src/isa/dx12 emitters and cost-planned
;;;; dispatch (dx12-emit-*, dx12-op-case, dx12-state-change-plan) over
;;;; tools/ctil/resolute/dx12.

(in-package :present)

(declaim (notinline present-gpu-open present-gpu-close))
(defun present-gpu-open (p) (declare (type present p) (ignorable p)) nil)
(defun present-gpu-close (p) (declare (type present p) (ignorable p)) nil)

(defun present-destroy-retired (p)
  (declare (type present p))
  (present-drain-retire-queues p (>= (max 1 (host-dx12p-in-flight)) 2)
                               host-dx12-release host-dx12p-shader-free))

(defun present-drain-retired (p &optional (flush-p t))
  "Flush and wait if requested, then drain both retired resource queues on P."
  (declare (type present p))
  (present-drain-retired-with p flush-p present-flush present-wait
                              present-destroy-retired (>= (max 1 (host-dx12p-in-flight)) 2)))

(defun present-retire-shader (p mod)
  "Retire evicted shader handle MOD and invalidate/retire cached PSOs referencing it."
  (declare (type present p) (type u64 mod))
  (when (= mod 0)
    (return-from present-retire-shader nil))
  (dotimes (i (pr-shader-count p))
    (when (= (aref (pr-shader-ptr p) i) mod)
      (setf (aref (pr-shader-ptr p) i) 0
            (aref (pr-shader-len p) i) 0
            (aref (pr-shader-owned p) i) 0)))
  (present-retire-shader-with p mod present-drain-retired))

(defun present-register-shader (ptr len &optional (owned t))
  "Register shader handle PTR of byte length LEN; retire evicted owned handles on ring wrap."
  (declare (type u64 ptr) (type u32 len))
  (when (= ptr 0)
    (return-from present-register-shader nil))
  (let ((p *present*)
        (own (if owned 1 0)))
    (declare (type u8 own))
    (dotimes (i (pr-shader-count p))
      (when (= (aref (pr-shader-ptr p) i) ptr)
        (setf (aref (pr-shader-len p) i) len
              (aref (pr-shader-owned p) i) own)
        (return-from present-register-shader nil)))
    (gfx-ring-alloc-slot slot (pr-shader-count p) (pr-shader-next p) (+dx12p-max-shaders+)
        (let ((old (aref (pr-shader-ptr p) slot))
              (old-own (aref (pr-shader-owned p) slot)))
          (declare (type u64 old) (type u8 old-own))
          (setf (aref (pr-shader-ptr p) slot) 0
                (aref (pr-shader-len p) slot) 0
                (aref (pr-shader-owned p) slot) 0)
          (when (and (/= old 0) (/= old-own 0))
            (present-retire-shader p old)))
      (setf (aref (pr-shader-ptr p) slot) ptr
            (aref (pr-shader-len p) slot) len
            (aref (pr-shader-owned p) slot) own)))
  nil)

(defun present-shader-size (p ptr)
  (declare (type present p) (type u64 ptr))
  (when (= ptr 0)
    (return-from present-shader-size 0))
  (cond ((= ptr (pr-vs-ptr p)) (pr-vs-len p))
        ((= ptr (pr-ps-ptr p)) (pr-ps-len p))
        ((= ptr (pr-clear-vs-ptr p)) (pr-clear-vs-len p))
        ((= ptr (pr-clear-ps-u-ptr p)) (pr-clear-ps-u-len p))
        ((= ptr (pr-clear-ps-i-ptr p)) (pr-clear-ps-i-len p))
        ((= ptr (pr-clear-ps-f-ptr p)) (pr-clear-ps-f-len p))
        ((= ptr (pr-tex-vs-ptr p)) (pr-tex-vs-len p))
        (t
         (dotimes (i 9)
           (when (= (aref (pr-tex-ps-ptr p) i) ptr)
             (return-from present-shader-size (aref (pr-tex-ps-len p) i))))
         (dotimes (i (pr-shader-count p) 0)
           (when (= (aref (pr-shader-ptr p) i) ptr)
             (return (aref (pr-shader-len p) i)))))))

(defun present-upload-slice ()
  "Byte capacity of a single frame-in-flight upload ring slice."
  (let ((total (host-dx12p-upload-size))
        (slots (max 1 (host-dx12p-in-flight))))
    (declare (type u32 total slots))
    (if (= total 0) 0 (floor total slots))))

(defun present-reset-upload (p)
  (declare (type present p))
  (let* ((slice (present-upload-slice))
         (base (wrap 32 (* (pr-slot p) slice))))
    (declare (type u32 slice base))
    (setf (pr-upload p) base)
    (dx12a-init (pr-arena p))))

(defun present-reset (p)
  "Reset shared and DX12-specific presenter state on P."
  (declare (type present p))
  (present-reset-common p)
  (setf (pr-device p) 0
        (pr-queue p) 0
        (pr-root-sig p) 0
        (pr-srv-heap p) 0
        (pr-sampler-heap p) 0
        (pr-cmd p) 0
        (pr-shader-count p) 0
        (pr-shader-next p) 0
        (pr-picture-put-idx p) 0
        (pr-vs-ptr p) 0
        (pr-vs-len p) 0
        (pr-ps-ptr p) 0
        (pr-ps-len p) 0
        (pr-clear-vs-ptr p) 0
        (pr-clear-vs-len p) 0
        (pr-clear-ps-u-ptr p) 0
        (pr-clear-ps-u-len p) 0
        (pr-clear-ps-i-ptr p) 0
        (pr-clear-ps-i-len p) 0
        (pr-clear-ps-f-ptr p) 0
        (pr-clear-ps-f-len p) 0
        (pr-tex-vs-ptr p) 0
        (pr-tex-vs-len p) 0)
  (dotimes (i 9)
    (setf (aref (pr-tex-ps-ptr p) i) 0
          (aref (pr-tex-ps-len p) i) 0))
  (dotimes (i (+dx12p-max-shaders+))
    (setf (aref (pr-shader-ptr p) i) 0
          (aref (pr-shader-len p) i) 0
          (aref (pr-shader-owned p) i) 0))
  nil)

(defun present-open (width height mode)
  (declare (type u32 width height mode))
  (let ((p *present*))
    (when (= (pr-open p) 1)
      (return-from present-open 0))
    (let ((rc (host-dx12p-open width height mode)))
      (declare (type s32 rc))
      (when (< rc 0)
        (return-from present-open rc))
      (present-reset p)
      (setf (pr-open p) 1
            (pr-width p) width
            (pr-height p) height
            (pr-mode p) mode
            (pr-device p) (host-dx12p-device)
            (pr-queue p) (host-dx12p-queue)
            (pr-root-sig p) (host-dx12p-root-signature)
            (pr-srv-heap p) (host-dx12p-srv-heap)
            (pr-sampler-heap p) (host-dx12p-sampler-heap)
            (pr-in-flight p) (logand (max 1 (min 8 (host-dx12p-in-flight))) #xFF))
      (present-dx12-ensure-shaders p)
      (present-reset-upload p)
      (present-gpu-open p)
      0)))

(defun present-close ()
  (let ((p *present*))
    (when (= (pr-open p) 1)
      (present-gpu-close p)
      (dotimes (i (pr-pipe-count p))
        (unless (= (aref (pr-pipe-handle p) i) 0)
          (host-dx12-release (aref (pr-pipe-handle p) i))
          (setf (aref (pr-pipe-handle p) i) 0)))
      (present-drain-retired p nil)
      (macrolet ((free-sh (ptr-acc &optional len-acc)
                   `(progn
                      (unless (= (,ptr-acc p) 0) (host-dx12p-shader-free (,ptr-acc p)))
                      (setf (,ptr-acc p) 0 ,@(when len-acc `((,len-acc p) 0))))))
        (free-sh pr-vs-ptr) (free-sh pr-ps-ptr)
        (free-sh pr-clear-vs-ptr pr-clear-vs-len)
        (free-sh pr-clear-ps-u-ptr pr-clear-ps-u-len)
        (free-sh pr-clear-ps-i-ptr pr-clear-ps-i-len)
        (free-sh pr-clear-ps-f-ptr pr-clear-ps-f-len)
        (free-sh pr-tex-vs-ptr pr-tex-vs-len))
      (dotimes (i 9)
        (unless (= (aref (pr-tex-ps-ptr p) i) 0)
          (host-dx12p-shader-free (aref (pr-tex-ps-ptr p) i)))
        (setf (aref (pr-tex-ps-ptr p) i) 0
              (aref (pr-tex-ps-len p) i) 0))
      (dotimes (i (pr-shader-count p))
        (let ((ptr (aref (pr-shader-ptr p) i))
              (own (aref (pr-shader-owned p) i)))
          (declare (type u64 ptr) (type u8 own))
          (when (and (/= ptr 0) (/= own 0))
            (host-dx12p-shader-free ptr)))
        (setf (aref (pr-shader-ptr p) i) 0
              (aref (pr-shader-len p) i) 0
              (aref (pr-shader-owned p) i) 0))
      (setf (pr-shader-count p) 0 (pr-shader-next p) 0)
      (setf (pr-pipeline p) 0 (pr-pipe-count p) 0 (pr-pipe-next p) 0)
      (when (/= (pr-pic-image p) 0)
        (host-dx12p-image-free (pr-pic-image p))
        (setf (pr-pic-image p) 0))
      (host-dx12p-close)
      (setf (pr-open p) 0
            (pr-cmd p) 0))
    0))

(defun present-poll ()
  (host-dx12p-poll))

(defun present-video-mode (width height aw ah)
  (declare (type u32 width height aw ah))
  (let ((p *present*))
    (when (= (pr-open p) 1)
      (host-dx12p-video-mode width height)
      (let* ((sz (host-dx12p-surface-size))
             (sw (ldb (byte 16 0) sz))
             (sh (ldb (byte 16 16) sz))
             (w (if (> sw 0) sw width))
             (h (if (> sh 0) sh height))
             (asp-w (if (> aw 0) aw width))
             (asp-h (if (> ah 0) ah height))
             (rect (present-fit-rect w h asp-w asp-h)))
        (declare (type u32 sz sw sh w h asp-w asp-h) (type u64 rect))
        (if (= rect 0)
            (host-dx12p-show-rect 0 0 w h)
            (host-dx12p-show-rect (ldb (byte 16 0) rect) (ldb (byte 16 16) rect)
                                  (ldb (byte 16 32) rect) (ldb (byte 16 48) rect)))))
    0))

(defun present-frame (p)
  (declare (type present p))
  (when (= (pr-cmd p) 0)
    (present-reset-upload p)
    (let ((cmd (host-dx12p-frame-begin)))
      (declare (type u64 cmd))
      (setf (pr-cmd p) cmd
            (pr-pipeline p) 0)
      (when (/= cmd 0)
        (present-destroy-retired p)
        (host-dx12-cmd-set-graphics-root-signature cmd (pr-root-sig p)))))
  (pr-cmd p))

(defun present-end-cmd (p)
  "Reset current command-list/PSO state and advance the frame-in-flight slot on P."
  (declare (type present p))
  (setf (pr-cmd p) 0
        (pr-pipeline p) 0
        (pr-slot p) (logand (mod (+ (pr-slot p) 1) (max 1 (host-dx12p-in-flight))) #xFF))
  nil)

(defun present-frame-end (p image)
  (declare (type present p) (type u32 image))
  (let ((rc (host-dx12p-frame-end image)))
    (declare (type s32 rc))
    (setf (pr-frames p) (wrap 32 (+ (pr-frames p) 1)))
    (present-end-cmd p)
    rc))

(defun present-wait () (host-dx12p-wait))
(defun present-flush (p)
  (declare (type present p))
  (unless (= (pr-cmd p) 0)
    (host-dx12p-flush)
    (present-end-cmd p))
  nil)
(defun present-pass-barrier ()
  (let ((p *present*))
    (when (= (pr-cmd p) 0)
      (present-frame p)))
  (host-dx12p-pass-barrier))

(defun present-bind-cbv (slot offset)
  (declare (type u32 slot offset))
  (let ((p *present*))
    (when (/= (pr-cmd p) 0)
      (host-dx12-cmd-set-graphics-root-constant-buffer-view
       (pr-cmd p) slot (host-dx12p-upload-gpu-va offset))))
  nil)

(defun present-target (width height format)
  (declare (type u32 width height format))
  (host-dx12p-image width height format))

(defun present-target-free (img) (declare (type u32 img)) (host-dx12p-image-free img))
(defun present-target-handle (img) (declare (type u32 img)) (host-dx12p-image-handle img))
(defun present-target-view (img) (declare (type u32 img)) (host-dx12p-image-view img))
(defun present-target-use (img use)
  (declare (type u32 img use))
  (let ((p *present*))
    (when (= (pr-cmd p) 0)
      (present-frame p)))
  (host-dx12p-image-use img use))

(defun present-upload (size align)
  "Reserve SIZE bytes aligned to ALIGN in the current frame's upload ring chunk, flushing if full."
  (declare (type u32 size align))
  (let* ((p *present*)
         (al (max 1 align))
         (slice (present-upload-slice))
         (base (wrap 32 (* (pr-slot p) slice)))
         (limit (+ (the u64 base) slice))
         (off (gfx-align-up-u32 (pr-upload p) al)))
    (declare (type u32 al slice base off) (type (unsigned-byte 64) limit))
    (when (and (/= (pr-cmd p) 0) (<= size slice) (> (+ (the u64 off) size) limit))
      (present-flush p)
      (present-frame p)
      (setq base (wrap 32 (* (pr-slot p) slice)))
      (setq off (gfx-align-up-u32 (pr-upload p) al)))
    (setf (pr-upload p) (wrap 32 (+ off size)))
    (setf (pr-uploads p) (wrap 32 (+ (pr-uploads p) 1)))
    off))

(defun present-reserve-upload (p bytes align can-flush)
  "Reserve BYTES aligned to ALIGN in P's current upload ring slice -> offset, or #xFFFFFFFF."
  (declare (type present p) (type u32 bytes align can-flush))
  (let* ((slice (present-upload-slice))
         (al (max 1 align)))
    (declare (type u32 slice al))
    (when (= bytes 0)
      (return-from present-reserve-upload (present-upload 0 al)))
    (when (and (> slice 0) (> bytes slice))
      (return-from present-reserve-upload #xFFFFFFFF))
    (dotimes (try 2)
      (declare (type u32 try))
      (let* ((off (gfx-align-up-u32 (pr-upload p) al))
             (slot-base (wrap 32 (* (pr-slot p) slice)))
             (slot-end (wrap 32 (+ slot-base slice))))
        (declare (type u32 off slot-base slot-end))
        (when (or (= slice 0)
                  (and (>= off slot-base) (>= (+ off bytes) off) (<= (+ off bytes) slot-end)))
          (return-from present-reserve-upload (present-upload bytes al)))
        (when (or (= can-flush 0) (= try 1))
          (return-from present-reserve-upload #xFFFFFFFF))
        (present-flush p)
        (present-wait)
        (present-frame p)))
    #xFFFFFFFF))

(defun present-put8 (off v) (declare (type u32 off v)) (host-dx12p-put8 off v))
(defun present-put16 (off v) (declare (type u32 off v)) (host-dx12p-put16 off v))
(defun present-put32 (off v) (declare (type u32 off v)) (host-dx12p-put32 off v))
(defun present-put-bytes (off src n)
  (declare (type u32 off n) (type (simple-array (unsigned-byte 8) (65536)) src))
  (host-dx12p-put-bytes off src n))
(defun present-upload-gpu-va (off) (declare (type u32 off)) (host-dx12p-upload-gpu-va off))
(defun present-shader-stage-arena () (pr-shader-arena *present*))

(define-texfmt-num-kind-fn dx12-format-int-kind
  :prefix "DXGI_FORMAT_" :host-p t
  :doc "0=float/norm, 1=UINT, 2=SINT for a DXGI_FORMAT render target.")

(defun present-dx12-clear-draw (p color-img fmt ikind r g b a mask x y w h)
  "Clear channels in MASK (bits R G B A) of COLOR-IMG in X Y W H via a fullscreen DXIL triangle."
  (declare (type present p) (type u32 color-img fmt x y w h) (type u8 ikind mask)
           (type single-float r g b a))
  (let* ((wmask (logand mask #xF))
         (cmd (if (/= (pr-cmd p) 0) (pr-cmd p) (present-frame p)))
         (ar (pr-arena p)))
    (declare (type u8 wmask))
    (when (= wmask 0)
      (return-from present-dx12-clear-draw 0))
    (when (= (present-dx12-ensure-clear-shaders p) 0)
      (when (= ikind 0)
        (dx12-emit-clear-rtv ar cmd (host-dx12p-image-view color-img) r g b a x y w h)
        (dx12a-reset ar))
      (return-from present-dx12-clear-draw 0))
    (let* ((sz (host-dx12p-image-size color-img))
           (iw (max 1 (ldb (byte 16 0) sz)))
           (ih (max 1 (ldb (byte 16 16) sz)))
           (off (present-upload 256 256))
           (cg *present-clear-gfx*))
      (declare (type u32 sz iw ih off))
      (setq cmd (if (/= (pr-cmd p) 0) (pr-cmd p) (present-frame p)))
      (gfx-put-4x32 present-put32 off (f32-bits r) (f32-bits g) (f32-bits b) (f32-bits a))
      (gfx-init-clear-gfx cg iw ih fmt (host-dx12p-image-view color-img)
                          (pr-clear-vs-ptr p)
                          (cond ((= ikind 2) (pr-clear-ps-i-ptr p))
                                ((= ikind 1) (pr-clear-ps-u-ptr p))
                                (t (pr-clear-ps-f-ptr p)))
                          wmask x y w h)
      (present-pass cg)
      (let ((pso (present-pipeline cg)))
        (declare (type u64 pso))
        (when (/= pso 0)
          (present-bind-cbv 0 off)
          (dx12-emit-draw cmd (gfx-code topology triangle-list) 0 3 1 0)))))
  0)

(defun present-dx12-clear-color (p cmd ar color-img r g b a wmask x y w h)
  "Clear COLOR-IMG channels in WMASK via RTV clear when possible, else fullscreen DXIL triangle."
  (declare (type present p) (type u64 cmd) (type dx12-arena ar)
           (type u32 color-img x y w h) (type u8 wmask) (type single-float r g b a))
  (host-dx12p-image-use color-img 0)
  (let* ((fmt (host-dx12p-image-format color-img))
         (ikind (dx12-format-int-kind fmt)))
    (declare (type u32 fmt) (type u8 ikind))
    (cond ((and (= ikind 0) (= wmask #xF))
           (dx12-emit-clear-rtv ar cmd (host-dx12p-image-view color-img) r g b a x y w h)
           (dx12a-reset ar))
          (t
           (present-dx12-clear-draw p color-img fmt ikind r g b a wmask x y w h))))
  0)

(defun present-clear-masked (color-img r g b a mask x y w h)
  "Clear colour channels in MASK (bits R G B A) of COLOR-IMG in rectangle X Y W H."
  (declare (type u32 color-img x y w h) (type u8 mask) (type single-float r g b a))
  (let ((wmask (logand mask #xF)))
    (declare (type u8 wmask))
    (when (or (= color-img 0) (= wmask 0) (= w 0) (= h 0))
      (return-from present-clear-masked 0))
    (let* ((p *present*)
           (cmd (if (/= (pr-cmd p) 0) (pr-cmd p) (present-frame p))))
      (present-dx12-clear-color p cmd (pr-arena p) color-img r g b a wmask x y w h)))
  0)

(defun present-clear (color-img depth-img r g b a depth stencil x y w h aspects)
  "Clear COLOR-IMG (RTV) and/or DEPTH-IMG (DSV) on the active DX12 command list."
  (declare (type u32 color-img depth-img stencil x y w h aspects)
           (type single-float r g b a depth))
  (let* ((p *present*)
         (cmd (if (/= (pr-cmd p) 0) (pr-cmd p) (present-frame p)))
         (ar (pr-arena p)))
    (when (and (/= color-img 0) (/= (logand aspects 1) 0))
      (present-dx12-clear-color p cmd ar color-img r g b a #xF x y w h))
    (when (and (/= depth-img 0) (/= (logand aspects 6) 0))
      (host-dx12p-image-use depth-img 0)
      (dx12-emit-clear-dsv ar cmd (host-dx12p-image-view depth-img) aspects depth stencil x y w h)
      (dx12a-reset ar))
    0))

(defun present-pass (g)
  "Record OMSetRenderTargets + RSSetViewports + RSSetScissorRects for core:gfx G."
  (declare (type core:gfx g))
  (let* ((p *present*)
         (cmd (if (/= (pr-cmd p) 0) (pr-cmd p) (present-frame p)))
         (ar (pr-arena p)))
    (dx12-emit-render-targets ar cmd g)
    (dx12-emit-viewports ar cmd g)
    (dx12-emit-scissors ar cmd g)
    (dx12a-reset ar)
    0))

(defun dx12-pipeline-key (g)
  "Compute a 64-bit key covering every field of G baked into Dx12GraphicsPipelineDesc."
  (declare (type core:gfx g))
  ;; Targets are currently single-sampled (SampleDesc.Count = 1), so key PSO sample count to 1.
  (gfx-hash-graphics-pipeline g (dx12-topology-type (gfx-primitive-topology g)) 1))

(defun present-pipeline (g)
  "Ensure shaders in G and bind a cached D3D12 graphics PSO matching G."
  (declare (type core:gfx g))
  (let* ((p *present*)
         (cmd (if (/= (pr-cmd p) 0) (pr-cmd p) (present-frame p)))
         (ar (pr-arena p)))
    (present-dx12-ensure-shaders p)
    (when (= (gfx-ref g program 0 identity) 0)
      (setf (gfx-ref g program 0 identity) (pr-vs-ptr p)))
    (when (= (gfx-ref g program 1 identity) 0)
      (setf (gfx-ref g program 1 identity) (pr-ps-ptr p)))
    (let* ((key (dx12-pipeline-key g))
           (pso (present-pipeline-find p key)))
      (declare (type (unsigned-byte 64) key pso))
      (when (= pso 0)
        (unless (present-pipeline-room-p p)
          (present-skip p 4)
          (return-from present-pipeline 0))
        (let ((vs-sz (present-shader-size p (gfx-ref g program 0 identity)))
              (ps-sz (present-shader-size p (gfx-ref g program 1 identity)))
              (saved-samples (gfx-multisample-samples g)))
          (declare (type u32 vs-sz ps-sz) (type u8 saved-samples))
          (setf (gfx-multisample-samples g) 1)
          (setq pso (dx12-emit-graphics-pipeline ar (pr-device p) (pr-root-sig p) g vs-sz ps-sz))
          (dx12a-reset ar)
          (setf (gfx-multisample-samples g) saved-samples))
        (when (= pso 0)
          (present-skip p 4)
          (return-from present-pipeline 0))
        (present-pipeline-store p key pso
                                (gfx-ref g program 0 identity)
                                (gfx-ref g program 1 identity)))
      (unless (= pso (pr-pipeline p))
        (setf (pr-pipeline p) pso)
        (host-dx12-cmd-set-graphics-root-signature cmd (pr-root-sig p))
        (host-dx12-cmd-set-pipeline-state cmd pso))
      pso)))

(defun present-draw (g vertex-count instance-count first-vertex base-instance indexed index-count first-index base-vertex)
  "Bind full dynamic state matching G and issue DrawInstanced or DrawIndexedInstanced."
  (declare (type core:gfx g)
           (type u32 vertex-count instance-count first-vertex base-instance indexed index-count first-index)
           (type s32 base-vertex))
  (let* ((p *present*)
         (cmd (if (/= (pr-cmd p) 0) (pr-cmd p) (present-frame p)))
         (ar (pr-arena p)))
    (when (= (present-pipeline g) 0)
      (return-from present-draw 0))
    (dx12-emit-state ar cmd g)
    (dx12a-reset ar)
    (if (= indexed 0)
        (dx12-emit-draw cmd (gfx-primitive-topology g) first-vertex vertex-count instance-count base-instance)
        (dx12-emit-draw-indexed cmd (gfx-primitive-topology g) index-count instance-count first-index base-vertex base-instance))
    (setf (pr-draws p) (wrap 32 (+ (pr-draws p) 1)))
    1))

;; ---- CPU picture presenter (for non-GPU consoles & shots) ----

(defun present-picture (width height)
  (declare (type u32 width height))
  (let ((p *present*))
    (when (or (= (pr-open p) 0) (= width 0) (= height 0) (> (* width height) +dx12p-pic-max-pixels+))
      (return-from present-picture 0))
    (when (or (= (pr-pic-image p) 0) (/= (pr-pic-width p) width) (/= (pr-pic-height p) height))
      (when (/= (pr-pic-image p) 0)
        (host-dx12p-image-free (pr-pic-image p)))
      (let ((img (host-dx12p-texture width height 1 1 1 (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM") 1)))
        (declare (type u32 img))
        (when (= img 0)
          (setf (pr-pic-image p) 0)
          (return-from present-picture 0))
        (setf (pr-pic-image p) img
              (pr-pic-width p) width
              (pr-pic-height p) height)))
    (setf (pr-picture-put-idx p) (present-upload (* width height 4) 256))
    1))

(defun present-picture-put (i rgba)
  (declare (type u32 i rgba))
  (let ((p *present*))
    (host-dx12p-put32 (wrap 32 (+ (pr-picture-put-idx p) (* i 4))) rgba)
    nil))

(defun present-picture-guest (ea)
  (declare (type u32 ea))
  (let* ((p *present*)
         (n (wrap 32 (* (pr-pic-width p) (pr-pic-height p))))
         (base (pr-picture-put-idx p)))
    (declare (type u32 n base))
    (dotimes (i n)
      (host-dx12p-put32 (wrap 32 (+ base (* i 4)))
                        (mem-read 32 (wrap 32 (+ ea (* i 4))) :le)))
    nil))

(defun present-show ()
  (let ((p *present*))
    (when (and (= (pr-open p) 1) (/= (pr-pic-image p) 0))
      (present-frame p)
      (host-dx12p-texture-copy (pr-pic-image p) 0 0 (pr-pic-width p) (pr-pic-height p) 1 (pr-picture-put-idx p))
      (present-frame-end p (pr-pic-image p)))
    0))

(defun present-show-black ()
  (let ((p *present*))
    (when (= (pr-open p) 1)
      (present-frame p)
      (let ((img (if (/= (pr-pic-image p) 0)
                     (pr-pic-image p)
                     (host-dx12p-image (max 1 (pr-width p)) (max 1 (pr-height p))
                                       (dx12-value "DXGI_FORMAT_R8G8B8A8_UNORM")))))
        (declare (type u32 img))
        (when (/= img 0)
          (setf (pr-pic-image p) img)
          (host-dx12p-image-use img 0)
          (dx12-emit-clear-rtv (pr-arena p) (pr-cmd p) (host-dx12p-image-view img)
                               0.0 0.0 0.0 1.0 0 0 0 0)
          (present-frame-end p img))))
    0))

(defun present-shot (path)
  (declare (type string path))
  (host-dx12p-dump path))

(defun present-pixel (x y) (declare (type u32 x y)) (host-dx12p-pixel x y))
(defun present-dump (path) (declare (type string path)) (host-dx12p-dump path))
(defun present-debug-errors () (host-dx12p-debug-errors))
