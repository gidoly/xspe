;;;; dx12hosts.lisp - Direct3D 12 presenter device-layer defhosts (tools/ctil/resolute/dx12/dx12.h).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each defhost matches tools/ctil/resolute/dx12/dx12.h 1:1. Reference bodies
;;;; record calls into *PRESENT-DX12-TRACE* and maintain a deterministic software
;;;; image/upload store for ECL and ctil --eval tests without hardware.

(in-package :present)

(defvar *present-dx12-trace* nil
  "When non-nil (or :ON), a list accumulating traced host_dx12p_* calls (newest first).")

(defvar *present-dx12-open* 0)
(defvar *present-dx12-width* 0)
(defvar *present-dx12-height* 0)
(defvar *present-dx12-slot* 0)
(defvar *present-dx12-cmd* 0)
(defvar *present-dx12-cmd-gen* 0)
(defvar *present-dx12-next-img* 1)
(defvar *present-dx12-next-srv* 513)
(defvar *present-dx12-next-smp* 1)
(defvar *present-dx12-next-shader* #x80000)
(defvar *present-dx12-shader-live* (make-hash-table :test 'eql))
(defvar *present-dx12-shader-made* 0)
(defvar *present-dx12-shader-freed* 0)
(defvar *present-dx12-shader-double-freed* 0)
(defvar *present-dx12-upload* (make-array 65536 :element-type '(unsigned-byte 8) :initial-element 0))
(defvar *present-dx12-img-fmt* (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *present-dx12-img-size* (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0))
(defvar *present-dx12-img-layers* (make-array 512 :element-type '(unsigned-byte 32) :initial-element 1))
(defvar *present-dx12-img-levels* (make-array 512 :element-type '(unsigned-byte 32) :initial-element 1))

(defun present-dx12-trace-reset (&optional trace)
  (setq *present-dx12-trace* (if trace (list :start) nil)
        *present-dx12-open* 0
        *present-dx12-width* 0
        *present-dx12-height* 0
        *present-dx12-slot* 0
        *present-dx12-cmd* 0
        *present-dx12-cmd-gen* 0
        *present-dx12-next-img* 1
        *present-dx12-next-srv* 513
        *present-dx12-next-smp* 1
        *present-dx12-next-shader* #x80000)
  (clrhash *present-dx12-shader-live*)
  (setq *present-dx12-shader-made* 0
        *present-dx12-shader-freed* 0
        *present-dx12-shader-double-freed* 0)
  (fill *present-dx12-upload* 0)
  (fill *present-dx12-img-fmt* 0)
  (fill *present-dx12-img-size* 0)
  (fill *present-dx12-img-layers* 1)
  nil)

(defun dx12p-trace (name &rest args)
  (when *present-dx12-trace*
    (push (cons name args) *present-dx12-trace*))
  nil)

(defhost host-dx12p-open ((width u32) (height u32) (mode u32)) s32
  (dx12p-trace "open" width height mode)
  (if (= (logand mode 3) 1)
      -5
      (progn
        (setq *present-dx12-open* 1
              *present-dx12-width* width
              *present-dx12-height* height
              *present-dx12-slot* 0
              *present-dx12-cmd* 0
              *present-dx12-cmd-gen* 0)
        0)))

(defhost host-dx12p-close () nil
  (dx12p-trace "close")
  (setq *present-dx12-open* 0 *present-dx12-slot* 0 *present-dx12-cmd* 0 *present-dx12-cmd-gen* 0)
  nil)

(defhost host-dx12p-device () u64 #x1001)
(defhost host-dx12p-root-signature () u64 #x1003)

(defhost host-dx12p-debug-errors () s32 0)
(defhost host-dx12p-guard-drops () u32 0)
(defhost host-dx12-is-uma () u32 0)
(defhost host-dx12-is-cc-uma () u32 0)
(defparameter *present-dx12-d24-wb-is-float* 0)
(defhost host-dx12p-d24-wb-is-float () u32 *present-dx12-d24-wb-is-float*)
(defhost host-dx12p-poll () s32 0)

(defun present-cap-uma-direct ()
  "Non-zero when the active DX12 adapter supports UMA direct texture uploads (honoring DX12_OFF)."
  (declare (values u32))
  (if (/= (host-dx12-is-uma) 0)
      (isa.dx12:dx12-on :uma)
      0))

(defun present-cap-gpu-upload-heap ()
  "Non-zero when the active DX12 adapter supports GPU upload heaps (D3D12_FEATURE_D3D12_OPTIONS16)."
  (declare (values u32))
  (isa.dx12:dx12-on :gpu-upload-heap))

(defun present-cap-enhanced-barriers ()
  "Non-zero when the active DX12 adapter supports Enhanced Barriers (OPTIONS12 + CommandList7::Barrier)."
  (declare (values u32))
  (if (and (/= (isa.dx12:dx12-on :enhanced-barriers) 0)
           (/= (isa.dx12:dx12-on "ID3D12GraphicsCommandList7::Barrier") 0))
      1
      0))

(defun present-cap-unrestricted-copy-pitch ()
  "Non-zero when the active DX12 adapter supports unrestricted buffer-texture copy pitch (OPTIONS13)."
  (declare (values u32))
  (isa.dx12:dx12-on :unrestricted-copy-pitch))

(defun present-cap-dynamic-depth-bias ()
  "Non-zero when the active DX12 adapter supports dynamic depth bias (OPTIONS16 + CommandList9::RSSetDepthBias)."
  (declare (values u32))
  (if (and (/= (isa.dx12:dx12-on :dynamic-depth-bias) 0)
           (/= (isa.dx12:dx12-on "ID3D12GraphicsCommandList9::RSSetDepthBias") 0))
      1
      0))

(defun present-cap-depth-bounds-test ()
  "Non-zero when the active DX12 adapter supports depth bounds test (OPTIONS2 + CommandList1::OMSetDepthBounds)."
  (declare (values u32))
  (if (and (/= (isa.dx12:dx12-on :depth-bounds-test) 0)
           (/= (isa.dx12:dx12-on "ID3D12GraphicsCommandList1::OMSetDepthBounds") 0))
      1
      0))

(defun present-cap-independent-stencil-ref ()
  "Non-zero when the active DX12 adapter supports independent front/back stencil ref (OPTIONS14 + CommandList8)."
  (declare (values u32))
  (if (and (/= (isa.dx12:dx12-on :independent-stencil-ref-mask) 0)
           (/= (isa.dx12:dx12-on "ID3D12GraphicsCommandList8::OMSetFrontAndBackStencilRef") 0))
      1
      0))

(defun present-cap-dynamic-strip-cut ()
  "Non-zero when the active DX12 adapter supports dynamic index-buffer strip cut (OPTIONS15 + CommandList9)."
  (declare (values u32))
  (if (and (/= (isa.dx12:dx12-on :dynamic-index-buffer-strip-cut) 0)
           (/= (isa.dx12:dx12-on "ID3D12GraphicsCommandList9::IASetIndexBufferStripCutValue") 0))
      1
      0))

(defun present-cap-root-signature-1-1 ()
  "Non-zero when the active DX12 adapter supports Root Signature 1.1 (D3D_ROOT_SIGNATURE_VERSION_1_1)."
  (declare (values u32))
  (isa.dx12:dx12-on :root-signature-1-1))

(defun present-cap-pso-stream ()
  "Non-zero when the active DX12 adapter supports ID3D12Device2::CreatePipelineState (PSO stream)."
  (declare (values u32))
  (if (and (/= (isa.dx12:dx12-on :pso-stream) 0)
           (/= (isa.dx12:dx12-on "ID3D12Device2::CreatePipelineState") 0))
      1
      0))

(defun present-cap-wave-size-32 ()
  "Non-zero when the active DX12 adapter supports SM 6.6 wave-size-32 (OPTIONS1 + SM 6.6)."
  (declare (values u32))
  (isa.dx12:dx12-on :wave-size-32))

(defun present-cap-dynamic-resources ()
  "Non-zero when the active DX12 adapter supports SM 6.6 bindless dynamic resources (SM 6.6 + RBT3)."
  (declare (values u32))
  (isa.dx12:dx12-on :dynamic-resources))

(defun present-cap-vp-rt-array-index-no-gs ()
  "Non-zero when the active DX12 adapter supports VP/RT array index without GS emulation (OPTIONS)."
  (declare (values u32))
  (isa.dx12:dx12-on :vp-rt-array-index-no-gs))

(defun present-cap-set-predication ()
  "Non-zero when the active DX12 adapter supports core conditional rendering (ID3D12GraphicsCommandList::SetPredication)."
  (declare (values u32))
  (if (and (/= (isa.dx12:dx12-on :set-predication) 0)
           (/= (isa.dx12:dx12-on "ID3D12GraphicsCommandList::SetPredication") 0))
      1
      0))

(defun present-cap-render-passes ()
  "Non-zero when D3D12 render passes (CommandList4::BeginRenderPass/EndRenderPass) are enabled (honoring DX12_OFF)."
  (declare (values u32))
  (isa.dx12:dx12-on :render-passes))

(defun present-cap-astc-ldr ()
  "Desktop Direct3D 12 does not expose native ASTC_LDR formats."
  (declare (values u32))
  0)

(defhost host-dx12p-title ((c u32)) nil
  (declare (ignore c))
  nil)

(defhost host-dx12p-title-fact ((which u32)) nil
  (declare (ignore which))
  nil)

(defhost host-dx12p-video-mode ((width u32) (height u32)) nil
  (dx12p-trace "video-mode" width height)
  nil)

(defhost host-dx12p-surface-size () u32
  (logior (logand *present-dx12-width* #xFFFF)
          (ash (logand *present-dx12-height* #xFFFF) 16)))

(defhost host-dx12p-show-rect ((x u32) (y u32) (w u32) (h u32)) nil
  (dx12p-trace "show-rect" x y w h)
  nil)

(defhost host-dx12p-image ((width u32) (height u32) (format u32)) u32
  (let ((id *present-dx12-next-img*))
    (incf *present-dx12-next-img*)
    (when (< id (length *present-dx12-img-fmt*))
      (setf (aref *present-dx12-img-fmt* id) format
            (aref *present-dx12-img-size* id) (logior (logand width #xFFFF) (ash (logand height #xFFFF) 16))))
    (dx12p-trace "image" id width height format)
    id))

(defhost host-dx12p-image-shared ((width u32) (height u32) (format u32)) u32
  (let ((id *present-dx12-next-img*))
    (incf *present-dx12-next-img*)
    (when (< id (length *present-dx12-img-fmt*))
      (setf (aref *present-dx12-img-fmt* id) format
            (aref *present-dx12-img-size* id) (logior (logand width #xFFFF) (ash (logand height #xFFFF) 16))))
    (dx12p-trace "image-shared" id width height format)
    id))

(defhost host-dx12p-image-export-handle ((image u32)) u64
  (dx12p-trace "image-export-handle" image)
  (if (= image 0) 0 (+ #x70000 image)))

(defhost host-dx12p-image-import-handle ((nt-handle u64) (width u32) (height u32) (format u32)) u32
  (if (= nt-handle 0)
      0
      (let ((id *present-dx12-next-img*))
        (incf *present-dx12-next-img*)
        (when (< id (length *present-dx12-img-fmt*))
          (setf (aref *present-dx12-img-fmt* id) format
                (aref *present-dx12-img-size* id) (logior (logand width #xFFFF) (ash (logand height #xFFFF) 16))))
        (dx12p-trace "image-import-handle" id nt-handle width height format)
        id)))

(defhost host-dx12p-close-handle ((nt-handle u64)) s32
  (dx12p-trace "close-handle" nt-handle)
  (if (= nt-handle 0) -1 0))

(defhost host-dx12p-image-format ((image u32)) u32
  (if (and (> image 0) (< image (length *present-dx12-img-fmt*)))
      (aref *present-dx12-img-fmt* image)
      0))

(defhost host-dx12p-image-size ((image u32)) u32
  (if (and (> image 0) (< image (length *present-dx12-img-size*)))
      (aref *present-dx12-img-size* image)
      0))

(defhost host-dx12p-image-view ((image u32)) u64
  (+ #x20000 (* image #x100)))

(defhost host-dx12p-texture ((width u32) (height u32) (depth u32) (layers u32) (levels u32) (format u32) (flags u32)) u32
  (let ((id *present-dx12-next-img*))
    (incf *present-dx12-next-img*)
    (when (< id (length *present-dx12-img-fmt*))
      (setf (aref *present-dx12-img-fmt* id) format
            (aref *present-dx12-img-size* id) (logior (logand width #xFFFF) (ash (logand height #xFFFF) 16))
            (aref *present-dx12-img-layers* id) (max 1 layers)
            (aref *present-dx12-img-levels* id) (max 1 levels)))
    (dx12p-trace "texture" id width height depth layers levels format flags)
    id))

(defhost host-dx12p-image-handle ((image u32)) u64
  (+ #x50000 (* image #x100)))

(defhost host-dx12p-image-free ((image u32)) nil
  (dx12p-trace "image-free" image)
  nil)

(defhost host-dx12p-image-use ((image u32) (use u32)) nil
  (dx12p-trace "image-use" image use)
  nil)

(defhost host-dx12p-texture-copy ((image u32) (level u32) (layer u32) (width u32) (height u32) (depth u32) (offset u32))
    nil
  (dx12p-trace "texture-copy" image level layer width height depth offset)
  nil)

(defhost host-dx12p-texture-copy-box ((image u32) (level u32) (layer u32) (x u32) (y u32) (z u32)
                                      (width u32) (height u32) (depth u32) (offset u32) (aspect u32))
    nil
  (dx12p-trace "texture-copy-box" image level layer x y z width height depth offset aspect)
  nil)

(defhost host-dx12p-copy-image-rect ((dst-image u32) (src-image u32) (sx u32) (sy u32) (width u32) (height u32)) nil
  (dx12p-trace "copy-image-rect" dst-image src-image sx sy width height)
  nil)

(defhost host-dx12p-copy-image-slice ((dst-image u32) (dst-layer u32) (src-image u32) (width u32) (height u32)) nil
  (dx12p-trace "copy-image-slice" dst-image dst-layer src-image width height)
  nil)

(defhost host-dx12p-copy-image-mip ((dst-image u32) (dst-level u32) (src-image u32) (width u32) (height u32)) u32
  (dx12p-trace "copy-image-mip" dst-image dst-level src-image width height)
  1)

(defhost host-dx12p-image-geom ((image u32) (out (simple-array u32 (7)))) u32
  (if (and (> image 0) (< image (length *present-dx12-img-fmt*))
           (/= (aref *present-dx12-img-fmt* image) 0))
      (let ((sz (aref *present-dx12-img-size* image))
            (ly (aref *present-dx12-img-layers* image)))
        (declare (type u32 sz ly))
        (setf (aref out 0) (logand sz #xFFFF)
              (aref out 1) (ash sz -16)
              (aref out 2) 1
              (aref out 3) (max 1 ly)
              (aref out 4) 1
              (aref out 5) (aref *present-dx12-img-fmt* image)
              (aref out 6) 0)
        1)
      0))

(defhost host-dx12p-copy-image-all ((dst-image u32) (src-image u32)) u32
  (dx12p-trace "copy-image-all" dst-image src-image)
  (if (or (= dst-image 0) (= src-image 0) (= dst-image src-image)) 0 1))

(defhost host-dx12p-blit-image-rect ((dst-image u32) (src-image u32) (dx u32) (dy u32) (dw u32) (dh u32)
                                     (sx u32) (sy u32) (sw u32) (sh u32) (dst-layer u32) (src-layer u32)
                                     (flags u8)) u32
  (dx12p-trace "blit-image-rect" dst-image src-image dx dy dw dh sx sy sw sh dst-layer src-layer flags)
  (let ((dl (if (and (> dst-image 0) (< dst-image (length *present-dx12-img-layers*))) (aref *present-dx12-img-layers* dst-image) 1))
        (sl (if (and (> src-image 0) (< src-image (length *present-dx12-img-layers*))) (aref *present-dx12-img-layers* src-image) 1)))
    (declare (type u32 dl sl))
    (cond ((or (= dst-image 0) (= src-image 0)
               (= dw 0) (= dh 0) (= sw 0) (= sh 0)
               (>= dst-layer (max 1 dl)) (>= src-layer (max 1 sl)))
           0)
          ((and (= dw sw) (= dh sh) (= flags 0))
           1)
          ((and (= src-layer 0) (= dst-layer 0))
           1)
          (t 0))))

(defhost host-dx12p-tex-stage-used () u32 0)

(defhost host-dx12p-tex-cpu-begin ((offset u32) (bytes u32)) nil
  (declare (ignore offset bytes))
  nil)

(defhost host-dx12p-tex-cpu-end () nil
  nil)

(defhost host-dx12p-detile-pso ((shader-handle u64) (shader-len u32)) u64
  (dx12p-trace "detile-pso" shader-handle shader-len)
  (if (or (= shader-handle 0) (= shader-len 0)) 0 1))

(defhost host-dx12p-detile-dispatch-to-tex ((pso u64) (upload-off u32) (src-total-bytes u32)
                                            (cbv-off u32) (dst-byte-off u32) (gx u32) (gy u32)
                                            (image u32) (level u32) (layer u32)
                                            (x u32) (y u32) (z u32) (width u32) (height u32) (depth u32)) u32
  (dx12p-trace "detile-dispatch-to-tex" pso upload-off src-total-bytes cbv-off dst-byte-off gx gy
               image level layer x y z width height depth)
  (if (or (= pso 0) (= image 0) (= width 0) (= height 0) (= gx 0) (= gy 0)) 0 1))

(defhost host-dx12p-detile-dispatch-ssbo ((pso u64) (hdr-up-off u32) (src-ssbo-off u32) (src-bytes u32)
                                          (dst-ssbo-off u32) (dst-bytes u32) (cbv-off u32) (dst-byte-off u32)
                                          (gx u32) (gy u32) (preserve-dst u32)) u32
  (dx12p-trace "detile-dispatch-ssbo" pso hdr-up-off src-ssbo-off src-bytes dst-ssbo-off dst-bytes
               cbv-off dst-byte-off gx gy preserve-dst)
  (if (or (= pso 0) (= src-bytes 0) (= dst-bytes 0) (= gx 0) (= gy 0)) 0 1))

(defhost host-dx12p-detile-ssbo-to-tex ((pso u64) (hdr-up-off u32) (src-ssbo-off u32) (src-bytes u32)
                                        (cbv-off u32) (dst-byte-off u32) (gx u32) (gy u32)
                                        (image u32) (level u32) (layer u32)
                                        (width u32) (height u32) (depth u32)) u32
  (dx12p-trace "detile-ssbo-to-tex" pso hdr-up-off src-ssbo-off src-bytes cbv-off dst-byte-off gx gy
               image level layer width height depth)
  (if (or (= pso 0) (= image 0) (= src-bytes 0) (= width 0) (= height 0) (= gx 0) (= gy 0)) 0 1))

(defhost host-dx12p-dma-dispatch-ssbo ((pso u64) (hdr-up-off u32) (hdr-bytes u32) (src-ssbo-off u32) (src-bytes u32)
                                       (dst-ssbo-off u32) (dst-bytes u32) (cbv-off u32) (dst-byte-off u32)
                                       (gx u32) (gy u32) (preserve-dst u32)) u32
  (dx12p-trace "dma-dispatch-ssbo" pso hdr-up-off hdr-bytes src-ssbo-off src-bytes dst-ssbo-off dst-bytes
               cbv-off dst-byte-off gx gy preserve-dst)
  (if (or (= pso 0) (= hdr-bytes 0) (= dst-bytes 0) (= gx 0) (= gy 0)) 0 1))

(defhost host-dx12p-detile-dispatch-readback ((pso u64) (upload-off u32) (src-total-bytes u32)
                                              (cbv-off u32) (dst-byte-off u32) (dst-bytes u32)
                                              (gx u32) (gy u32) (preserve-dst u32) (dst-up-off u32)) u32
  (dx12p-trace "detile-dispatch-readback" pso upload-off src-total-bytes cbv-off dst-byte-off dst-bytes
               gx gy preserve-dst dst-up-off)
  (if (or (= pso 0) (= src-total-bytes 0) (= dst-bytes 0) (= gx 0) (= gy 0)) 0 1))

(defhost host-dx12p-rtwb-dispatch ((pso u64) (image u32) (width u32) (height u32)
                                   (d-hbpp u32) (s-hbpp u32) (hdr-up-off u32) (cbv-off u32)
                                   (src-off u32) (src-pitch u32) (aux-off u32) (aux-pitch u32)
                                   (dst-off u32) (dst-bytes u32) (gx u32) (gy u32)) u32
  (dx12p-trace "rtwb-dispatch" pso image width height d-hbpp s-hbpp hdr-up-off cbv-off
               src-off src-pitch aux-off aux-pitch dst-off dst-bytes gx gy)
  (if (or (= pso 0) (= image 0) (= width 0) (= height 0) (= dst-bytes 0) (= gx 0) (= gy 0)) 0 1))

(defhost host-dx12p-idxrepack-dispatch ((pso u64) (upload-off u32) (src-total-bytes u32)
                                        (cbv-off u32) (dst-byte-off u32) (out-bytes u32)
                                        (gx u32) (gy u32)) u32
  (dx12p-trace "idxrepack-dispatch" pso upload-off src-total-bytes cbv-off dst-byte-off out-bytes gx gy)
  #xFFFFFFFF)

(defhost host-dx12p-idxrepack-so-dispatch ((pso u64) (hdr-upload-off u32)
                                           (so-gpu-va u64) (so-byte-off u32) (src-bytes u32)
                                           (cbv-off u32) (dst-byte-off u32) (out-bytes u32)
                                           (gx u32) (gy u32)) u32
  (dx12p-trace "idxrepack-so-dispatch" pso hdr-upload-off so-gpu-va so-byte-off src-bytes
               cbv-off dst-byte-off out-bytes gx gy)
  #xFFFFFFFF)

(defhost host-dx12p-idxrepack-gpu-va ((offset u32)) u64
  (declare (ignore offset))
  0)

(defhost host-dx12p-texdec-init-pool ((upload-off u32) (pool-bytes u32)) u32
  (dx12p-trace "texdec-init-pool" upload-off pool-bytes)
  (if (= pool-bytes 0) 0 (logand (+ pool-bytes 255) (lognot 255))))

(defhost host-dx12p-texdec-dispatch-to-tex ((detile-pso u64) (dec-pso u64) (upload-off u32) (src-total-bytes u32)
                                            (detile-cbv-off u32) (dec-cbv-off u32)
                                            (dec-hdr-up-off u32) (dec-hdr-uav-off u32)
                                            (detile-gx u32) (detile-gy u32) (dec-gx u32) (dec-gy u32)
                                            (dst-byte-off u32) (image u32) (level u32) (layer u32)
                                            (x u32) (y u32) (z u32) (width u32) (height u32) (depth u32)) u32
  (dx12p-trace "texdec-dispatch-to-tex" detile-pso dec-pso upload-off src-total-bytes
               detile-cbv-off dec-cbv-off dec-hdr-up-off dec-hdr-uav-off
               detile-gx detile-gy dec-gx dec-gy dst-byte-off image level layer x y z width height depth)
  (if (or (= dec-pso 0) (= image 0) (= width 0) (= height 0) (= dec-gx 0) (= dec-gy 0)) 0 1))

(defhost host-dx12p-texdec-dispatch-mips-to-tex ((dec-pso u64) (upload-off u32) (src-total-bytes u32)
                                                 (dec-cbv-off u32) (dec-gx u32) (dec-gy u32)
                                                 (image u32) (first-level u32) (level-count u32) (layer u32)) u32
  (dx12p-trace "texdec-dispatch-mips-to-tex" dec-pso upload-off src-total-bytes dec-cbv-off dec-gx dec-gy
               image first-level level-count layer)
  (let ((t-levels (if (< image (length *present-dx12-img-levels*)) (aref *present-dx12-img-levels* image) 1)))
    (if (or (= dec-pso 0) (= image 0) (= level-count 0) (> level-count 16) (= dec-gx 0) (= dec-gy 0)
            (>= first-level t-levels) (> level-count (- t-levels first-level)))
        0 1)))

(defhost host-dx12p-execute-indirect ((kind u32) (arg-src u32) (arg-off u64)
                                      (count-src u32) (count-off u64) (max-count u32) (stride u32)) u32
  (dx12p-trace "execute-indirect" kind arg-src (wrap 32 arg-off) count-src (wrap 32 count-off) max-count stride)
  1)

(defhost host-dx12p-write-gpu-sem ((ssbo-off u32) (up-off u32) (four-words u32)) u32
  (dx12p-trace "write-gpu-sem" ssbo-off up-off four-words)
  0)

(defhost host-dx12p-set-predication ((src u32) (offset u64) (invert u32)) u32
  (dx12p-trace "set-predication" src (wrap 32 offset) invert)
  1)

(defhost host-dx12p-query-begin () u32
  (dx12p-trace "query-begin")
  1)

(defhost host-dx12p-query-end () nil
  (dx12p-trace "query-end")
  nil)

(defhost host-dx12p-query-room () u32
  8192)

(defhost host-dx12p-query-clear () nil
  (dx12p-trace "query-clear")
  nil)

(defhost host-dx12p-query-read () u64
  0)

(defhost host-dx12p-query-mark () u32
  (dx12p-trace "query-mark")
  1)

(defhost host-dx12p-query-mark-read ((id u32)) u64
  (declare (ignore id))
  0)

(defhost host-dx12p-query-marks-reset () nil
  (dx12p-trace "query-marks-reset")
  nil)

(defhost host-dx12p-query-copy-mark ((id u32) (dst-off u32) (max-segs u32)) u32
  (dx12p-trace "query-copy-mark" id dst-off max-segs)
  0)

(defhost host-dx12p-qpred-dispatch ((pso u64) (cbv-off u32) (init-up-off u32)
                                    (init-dst-off u32) (init-bytes u32)) u32
  (dx12p-trace "qpred-dispatch" (wrap 32 pso) cbv-off init-up-off init-dst-off init-bytes)
  1)

(defhost host-dx12p-srv-make ((image u32) (format u32) (view-type u32) (mapping u32) (levels u32)) u32
  (let ((id *present-dx12-next-srv*))
    (incf *present-dx12-next-srv*)
    (dx12p-trace "srv-make" id image format view-type mapping levels)
    id))

(defhost host-dx12p-srv-free ((srv-id u32)) nil
  (dx12p-trace "srv-free" srv-id)
  nil)

(defhost host-dx12p-srv-base-image ((srv-id u32)) u32
  srv-id)

(defhost host-dx12p-sampler-make ((p-desc u64)) u32
  (declare (ignore p-desc))
  (let ((id *present-dx12-next-smp*))
    (incf *present-dx12-next-smp*)
    (dx12p-trace "sampler-make" id)
    id))

(defhost host-dx12p-sampler-free ((smp-id u32)) nil
  (dx12p-trace "sampler-free" smp-id)
  nil)

(defhost host-dx12p-texture-slots ((srv-slot u32) (smp-slot u32)) nil
  (dx12p-trace "texture-slots" srv-slot smp-slot)
  nil)

(defhost host-dx12p-bind-inline-cbvs ((count u32)
                                      (slots (simple-array (unsigned-byte 32) (32)))
                                      (offsets (simple-array (unsigned-byte 32) (32)))
                                      (direct-gvas (simple-array (unsigned-byte 64) (32))))
    nil
  (declare (ignore slots offsets direct-gvas))
  (dx12p-trace "bind-inline-cbvs" count)
  nil)

(defhost host-dx12p-bind-cbv-table ((root-slot u32)
                                    (stage u32)
                                    (count u32)
                                    (gpu-vas (simple-array (unsigned-byte 64) (18)))
                                    (sizes (simple-array (unsigned-byte 32) (18))))
    nil
  (declare (ignore gpu-vas sizes))
  (dx12p-trace "bind-cbv-table" root-slot stage count)
  nil)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defconstant +present-tex-units+ 32
    "the texture units of a draw: the length of the arrays below and of the root signature's two tables. DX12P_TEX_UNITS in C."))

(defhost host-dx12p-bind-textures ((mask u32)
                                   (srv-ids (simple-array (unsigned-byte 32) (#.+present-tex-units+)))
                                   (smp-ids (simple-array (unsigned-byte 32) (#.+present-tex-units+))))
    nil
  (declare (ignore srv-ids smp-ids))
  (dx12p-trace "bind-textures" mask)
  nil)

(defhost host-dx12p-sign-dxil ((bytes (simple-array (unsigned-byte 8) (1048576))) (len u32)) s32
  (declare (ignore bytes len))
  0)

(defhost host-dx12p-shader-make ((bytes (simple-array (unsigned-byte 8) (1048576))) (len u32)) u64
  (declare (ignore bytes len))
  (let ((h *present-dx12-next-shader*))
    (incf *present-dx12-next-shader* #x100)
    (setf (gethash h *present-dx12-shader-live*) t)
    (incf *present-dx12-shader-made*)
    h))

(defhost host-dx12p-shader-free ((handle u64)) nil
  (unless (= handle 0)
    (if (gethash handle *present-dx12-shader-live*)
        (progn
          (remhash handle *present-dx12-shader-live*)
          (incf *present-dx12-shader-freed*))
        (incf *present-dx12-shader-double-freed*)))
  nil)

(defhost host-dx12p-upload-buffer ((k u32)) u64
  (declare (ignore k))
  #x60000)

(defhost host-dx12p-upload-gpu-va ((offset u32)) u64
  (+ #x10000000 offset))

(defhost host-dx12p-upload-size () u32 (* 64 1024 1024))
;; Device-free traces model the existing two-slot presenter. Hardware reports
;; the actual capacities selected at open, including the per-slot staging span.
(defhost host-dx12p-in-flight () u32 2)
(defhost host-dx12p-ssbo-size () u32 (host-dx12p-upload-size))
(defhost host-dx12p-cs-cb-size () u32 (ash (host-dx12p-ssbo-size) -5))
(defhost host-dx12p-writeback-size () u32 (ash (host-dx12p-ssbo-size) -2))
(defhost host-dx12p-tex-stage-slot-size () u32 (floor (host-dx12p-upload-size) (host-dx12p-in-flight)))
(defhost host-dx12p-recording () u32 (if (/= *present-dx12-cmd* 0) 1 0))
(defhost host-dx12p-slot () u32 *present-dx12-slot*)
(defhost host-dx12p-cmd () u64 *present-dx12-cmd*)
(defhost host-dx12p-cmd-gen () u64 *present-dx12-cmd-gen*)

(defhost host-dx12p-put8 ((offset u32) (value u32)) nil
  (when (< offset (length *present-dx12-upload*))
    (setf (aref *present-dx12-upload* offset) (logand value #xFF)))
  nil)

(defhost host-dx12p-put16 ((offset u32) (value u32)) nil
  (when (< (1+ offset) (length *present-dx12-upload*))
    (setf (aref *present-dx12-upload* offset) (ldb (byte 8 0) value)
          (aref *present-dx12-upload* (1+ offset)) (ldb (byte 8 8) value)))
  nil)

(defhost host-dx12p-put32 ((offset u32) (value u32)) nil
  (when (< (+ offset 3) (length *present-dx12-upload*))
    (setf (aref *present-dx12-upload* offset) (ldb (byte 8 0) value)
          (aref *present-dx12-upload* (1+ offset)) (ldb (byte 8 8) value)
          (aref *present-dx12-upload* (+ offset 2)) (ldb (byte 8 16) value)
          (aref *present-dx12-upload* (+ offset 3)) (ldb (byte 8 24) value)))
  nil)

(defhost host-dx12p-put-bytes ((offset u32) (src (simple-array (unsigned-byte 8) (262144))) (bytes u32)) nil
  (let ((n (min bytes (if (< offset (length *present-dx12-upload*))
                          (- (length *present-dx12-upload*) offset)
                          0))))
    (dotimes (i n)
      (setf (aref *present-dx12-upload* (+ offset i)) (aref src i))))
  nil)

(defhost host-dx12p-put-wmem ((offset u32) (ea u64) (bytes u32)) nil
  (dx12p-trace "put-wmem" offset ea bytes)
  nil)
(defhost host-dx12p-get-wmem ((dst (simple-array (unsigned-byte 8) (262144))) (dst-off u32) (ea u64) (bytes u32)) nil
  (declare (ignore dst dst-off))
  (dx12p-trace "get-wmem" ea bytes)
  nil)
(defhost host-dx12p-wb-to-wmem ((wb-off u32) (ea u64) (bytes u32)) nil
  (dx12p-trace "wb-to-wmem" wb-off ea bytes)
  nil)
(defhost host-dx12p-wb-mapped-to-wmem ((wb-off u32) (ea u64) (bytes u32)) nil
  (dx12p-trace "wb-mapped-to-wmem" wb-off ea bytes)
  nil)

(defhost host-dx12p-nvdec-publish ((luma-ea u64) (luma-lim u32) (chroma-ea u64) (chroma-lim u32)
                                   (y-pitch u32) (uv-pitch u32) (bh u32) (ch u32)
                                   (up-y-off u32) (up-uv-off u32)) u32
  (declare (ignore luma-ea luma-lim chroma-ea chroma-lim y-pitch uv-pitch bh ch up-y-off up-uv-off))
  0)
(defhost host-dx12p-nvdec-find ((luma-ea u64) (chroma-ea u64)) u32
  (declare (ignore luma-ea chroma-ea))
  0)
(defhost host-dx12p-nvdec-info ((slot1 u32) (field u32)) u32
  (declare (ignore slot1 field))
  0)
(defhost host-dx12p-nvdec-invalidate-va ((va u64) (bytes u64)) u32
  (declare (ignore va bytes))
  0)
(defhost host-dx12p-nvdec-invalidate-ch ((ch u32)) nil
  (declare (ignore ch))
  nil)
(defhost host-dx12p-detile-dispatch-readback-nvdec ((pso u64) (hdr-up-off u32) (hdr-bytes u32) (cbv-off u32)
                                                    (slot1 u32) (luma-ea u64) (chroma-ea u64) (gen u32)
                                                    (src-y-byte-off u32) (src-uv-byte-off u32)
                                                    (dst-byte-off u32) (dst-bytes u32) (gx u32) (gy u32)
                                                    (preserve-dst u32) (dst-up-off u32)) u32
  (declare (ignore pso hdr-up-off hdr-bytes cbv-off slot1 luma-ea chroma-ea gen src-y-byte-off src-uv-byte-off dst-byte-off dst-bytes gx gy preserve-dst dst-up-off))
  0)

(defhost host-dx12p-zero ((offset u32) (bytes u32)) nil
  (let ((n (min bytes (if (< offset (length *present-dx12-upload*))
                          (- (length *present-dx12-upload*) offset)
                          0))))
    (dotimes (i n)
      (setf (aref *present-dx12-upload* (+ offset i)) 0)))
  nil)

(defhost host-dx12p-get ((offset u32) (bytes u32)) u32
  (declare (ignore offset bytes))
  0)

(defhost host-dx12-cmd-lock () nil
  nil)

(defhost host-dx12-cmd-unlock () nil
  nil)

(defhost host-dx12p-frame-begin () u64
  (dx12p-trace "frame-begin")
  (setq *present-dx12-cmd* #x9001
        *present-dx12-cmd-gen* (+ *present-dx12-cmd-gen* 1))
  #x9001)

(defhost host-dx12p-frame-prepare ((image u32)) s32
  (dx12p-trace "frame-prepare" image)
  0)

(defhost host-dx12p-frame-submit ((image u32)) s32
  (dx12p-trace "frame-submit" image)
  (setq *present-dx12-cmd* 0
        *present-dx12-slot* (mod (+ *present-dx12-slot* 1) (max 1 (host-dx12p-in-flight)))
        *present-dx12-cmd-gen* (+ *present-dx12-cmd-gen* 1))
  0)

(defhost host-dx12p-set-flip-v ((flip u32)) nil
  (dx12p-trace "set-flip-v" flip)
  nil)

(defhost host-dx12p-set-present-blit ((vs0 u64) (vs0-len u32) (vs1 u64) (vs1-len u32) (ps u64) (ps-len u32)) s32
  (dx12p-trace "set-present-blit" vs0 vs0-len vs1 vs1-len ps ps-len)
  0)

(defhost host-dx12p-set-present-blit-flip-h ((vs2 u64) (vs2-len u32) (vs3 u64) (vs3-len u32)) s32
  (dx12p-trace "set-present-blit-flip-h" vs2 vs2-len vs3 vs3-len)
  0)

(defhost host-dx12p-set-present-blit-depth ((ps u64) (ps-len u32)) s32
  (dx12p-trace "set-present-blit-depth" ps ps-len)
  0)

(defhost host-dx12p-set-present-blit-ds ((ps u64) (ps-len u32) (stbit u64) (stbit-len u32)) s32
  (dx12p-trace "set-present-blit-ds" ps ps-len stbit stbit-len)
  0)

(defhost host-dx12p-blit-image ((src u32) (dst u32) (dx u32) (dy u32) (dw u32) (dh u32) (flip-v u32)) s32
  (dx12p-trace "blit-image" src dst dx dy dw dh flip-v)
  0)

(defhost host-dx12p-frame-present () s32
  (dx12p-trace "frame-present")
  0)

(defhost host-dx12p-frame-end ((image u32)) s32
  (dx12p-trace "frame-end" image)
  0)

(defhost host-dx12p-wait () nil
  (dx12p-trace "wait")
  nil)

(defhost host-dx12p-wait-last () nil
  (dx12p-trace "wait-last")
  nil)

(defparameter *ref-dx12-timeline* 0)
(declaim (type u64 *ref-dx12-timeline*))

(defhost host-dx12p-timeline-submitted () u64
  *ref-dx12-timeline*)

(defhost host-dx12p-timeline-completed () u64
  *ref-dx12-timeline*)

(defhost host-dx12p-wait-timeline ((ticket u64)) nil
  (dx12p-trace "wait-timeline" ticket)
  nil)

(defhost host-dx12p-flush () nil
  (dx12p-trace "flush")
  (when (/= *present-dx12-cmd* 0)
    (setq *present-dx12-cmd* 0
          *present-dx12-slot* (mod (+ *present-dx12-slot* 1) (max 1 (host-dx12p-in-flight)))
          *present-dx12-cmd-gen* (+ *present-dx12-cmd-gen* 1)
          *ref-dx12-timeline* (+ *ref-dx12-timeline* 1)))
  nil)

(defhost host-dx12p-read-image-rect ((image u32) (x u32) (y u32) (width u32) (height u32)
                                     (offset u32) (texel-bytes u32) (plane u32))
    s32
  (dx12p-trace "read-image-rect" image x y width height offset texel-bytes plane)
  0)

(defhost host-dx12p-pixel ((x u32) (y u32)) u32
  (declare (ignore x y))
  0)

(defhost host-dx12p-cs-bind-textures ((mask u32)
                                   (srv-ids (simple-array (unsigned-byte 32) (#.+present-tex-units+)))
                                   (smp-ids (simple-array (unsigned-byte 32) (#.+present-tex-units+))))
    nil
  (declare (ignore srv-ids smp-ids))
  (dx12p-trace "cs-bind-textures" mask)
  nil)

(defhost host-dx12p-cs-bind-uavs ((mask u32)
                                  (img-ids (simple-array (unsigned-byte 32) (8)))
                                  (dims (simple-array (unsigned-byte 32) (8))))
    s32
  (declare (ignore img-ids dims))
  (dx12p-trace "cs-bind-uavs" mask)
  1)

(defhost host-dx12p-gfx-bind-uavs ((mask u32)
                                   (img-ids (simple-array (unsigned-byte 32) (8)))
                                   (dims (simple-array (unsigned-byte 32) (8))))
    s32
  (declare (ignore img-ids dims))
  (dx12p-trace "gfx-bind-uavs" mask)
  1)

(defhost host-dx12p-bind-uav-u1 ((dst-off u32) (upload-off u32) (bytes u32)) nil
  (dx12p-trace "bind-uav-u1" dst-off upload-off bytes)
  nil)
(defhost host-dx12p-copy-up-to-ssbo ((dst-off u32) (upload-off u32) (bytes u32)) s32
  (dx12p-trace "copy-up-to-ssbo" dst-off upload-off bytes)
  1)
(defhost host-dx12p-copy-ssbo ((dst-off u32) (src-off u32) (bytes u32)) s32
  (dx12p-trace "copy-ssbo" dst-off src-off bytes)
  1)
(defhost host-dx12p-copy-ssbo-to-tex ((image u32) (level u32) (layer u32) (width u32) (height u32) (depth u32)
                                      (src-off u32) (row-pitch u32)) s32
  (dx12p-trace "copy-ssbo-to-tex" image level layer width height depth src-off row-pitch)
  1)

(defhost host-dx12p-ssbo-gpu-va ((offset u32)) u64
  (dx12p-trace "ssbo-gpu-va" offset)
  (wrap 64 (+ #x200000000 offset)))

(defhost host-dx12p-copy-up-to-cb ((dst-off u32) (up-off u32) (bytes u32)) s32
  (dx12p-trace "copy-up-to-cb" dst-off up-off bytes)
  1)

(defhost host-dx12p-copy-ssbo-to-cb ((dst-off u32) (src-off u32) (bytes u32)) s32
  (dx12p-trace "copy-ssbo-to-cb" dst-off src-off bytes)
  1)

(defhost host-dx12p-cb-gpu-va ((offset u32)) u64
  (dx12p-trace "cb-gpu-va" offset)
  (wrap 64 (+ #x300000000 offset)))

(defhost host-dx12p-cs-barrier () nil
  (dx12p-trace "cs-barrier")
  nil)

(defhost host-dx12p-read-ssbo ((src-off u32) (bytes u32)) s32
  (dx12p-trace "read-ssbo" src-off bytes)
  0)

(defhost host-dx12p-read-ssbo-at ((src-off u32) (dst-off u32) (bytes u32) (total-bytes u32)) s32
  (dx12p-trace "read-ssbo-at" src-off dst-off bytes total-bytes)
  0)

(defhost host-dx12p-read-ssbo-ring ((src-off u32) (dst-off u32) (bytes u32) (end-batch u32)) s32
  (dx12p-trace "read-ssbo-ring" src-off dst-off bytes end-batch)
  0)

(defhost host-dx12p-dump ((path string)) s32
  (dx12p-trace "dump" path)
  0)
(defhost host-dx12p-so-buf-make ((bytes u64)) u64
  (declare (ignore bytes))
  0)
(defhost host-dx12p-so-buf-free ((gpu-va u64)) nil
  (declare (ignore gpu-va))
  nil)
(defhost host-dx12p-so-barrier ((gpu-va u64) (to-uav u32)) nil
  (declare (ignore gpu-va to-uav))
  nil)
(defhost host-dx12p-so-bind ((b0 u64) (b1 u64) (b2 u64) (b3 u64) (param-off u32)) u32
  (declare (ignore b0 b1 b2 b3 param-off))
  0)

;; Run-layer title compatibility (src/run/machine.lisp)
(defun host-vkp-title (c)
  (declare (type u32 c))
  (host-dx12p-title c)
  nil)

(defun host-vkp-title-fact (which)
  (declare (type u32 which))
  (host-dx12p-title-fact which)
  nil)

(defun present-host-mem-import-align ()
  "Minimum host pointer and size alignment (bytes) for zero-copy import on DX12 (0 unless UMA import is active)."
  0)

(defun present-cap-host-mem-import ()
  "Non-zero (+GFX-CAP-HOST-MEM-IMPORT+) when DX12 supports zero-copy host memory import, else 0."
  (if (> (present-host-mem-import-align) 0)
      +gfx-cap-host-mem-import+
      0))

;; DX12 Mesh Shader (Tier 1, ID3D12Device2 + ID3D12GraphicsCommandList6) support
(defhost host-dx12p-mesh-supported () u32
  0)
(defhost host-dx12p-mesh-pipeline ((as-ptr u64) (as-len u32) (ms-ptr u64) (ms-len u32)
                                   (ps-ptr u64) (ps-len u32) (rt-fmt u32) (ds-fmt u32) (flags u32)) u64
  (declare (ignore as-ptr as-len ms-ptr ms-len ps-ptr ps-len rt-fmt ds-fmt flags))
  0)
(defhost host-dx12p-mesh-pipeline-free ((pso u64)) nil
  (declare (ignore pso))
  nil)
(defhost host-dx12p-dispatch-mesh ((pso u64) (gx u32) (gy u32) (gz u32)) nil
  (dx12p-trace "dispatch-mesh" pso gx gy gz)
  nil)

;; Persistent device-local GPU buffer pool (pbuf_pool.h + pbufcache.lisp)
(defhost host-dx12p-pbuf-supported-p () u32
  0)
(defhost host-dx12p-pbuf-alloc ((bytes u32)) u64
  (declare (ignore bytes))
  0)
(defhost host-dx12p-pbuf-free ((handle u64)) nil
  (declare (ignore handle))
  nil)
(defhost host-dx12p-pbuf-patch ((handle u64) (dst-off u32) (upload-off u32) (bytes u32)) u32
  (declare (ignore handle dst-off upload-off bytes))
  0)
(defhost host-dx12p-pbuf-gpu-va ((handle u64)) u64
  (declare (ignore handle))
  0)

;;; ---- host settings of the Direct3D 12 presenter (tools/ctil/resolute/dx12/) ------------------------

(define-host-setting "DX12_ADAPTER" "N"
  "the DXGI adapter by index (default: the first hardware one that makes a Direct3D 12 device, else a software one)")
(define-host-setting "DX12_OFF" "KEYS"
  "Direct3D 12 features turned off, a comma list of names or 0x keys (default: none)")
(define-host-setting "DX12_DEBUG" "0"
  "1 turns the Direct3D 12 debug layer on (default: 0, off)")
(define-host-setting "DX12_DEBUG_INFO" "1"
  "print the Direct3D 12 debug layer's information messages too (default: errors and warnings)")
(define-host-setting "DX12_UPLOAD_HOST" "1"
  "1 keeps the Direct3D 12 upload ring in system memory (default: 0, the GPU's own where there is an upload heap in it)")
(define-host-setting "DXIL_DLL" "FILE"
  "the dxil.dll that signs shaders (default: the newest under the Windows Kits' bin)")
(define-host-setting "DX12_VALIDATE_DXIL" "0"
  "1 validates and signs DXIL through dxil.dll even when DX12_DEBUG is off (default: 0, pure-C99 DXBC MD5 signing)")
(define-host-setting "SHADE_DEBUG" "N"
  "the presenter's shader debug view, the machine's (default 0: none)")
(define-host-setting "ASYNC_PSO" "0"
  "0 disables the off-thread cold PSO compiler and compiles pipelines synchronously (default 1: enabled, off with --deterministic)")
(define-host-setting "ASYNC_REC" "0"
  "0 disables off-thread Direct3D 12 command recording and records inline on the caller thread (default 1: enabled, off with --deterministic)")
(define-host-setting "ASYNC_RETIRE" "0"
  "0 disables off-thread Direct3D 12 resource retirement and retires inline on the caller thread (default 1: enabled, off with --deterministic)")
(define-host-setting "DX12P_TIMELINE_STATS" "1"
  "print Direct3D 12 timeline fence ticket, wait, wait-skip, and deferred-reclaim totals on close (default 0: off)")

(host-does :gpu-wait host-dx12p-wait host-dx12p-wait-last host-dx12p-wait-timeline host-dx12p-flush host-dx12p-frame-begin
           host-dx12p-frame-prepare host-dx12p-frame-submit host-dx12p-frame-present
           host-dx12p-frame-end host-dx12p-read-image-rect host-dx12p-read-ssbo
           host-dx12p-read-ssbo-at host-dx12p-detile-dispatch-readback
           host-dx12p-nvdec-publish host-dx12p-detile-dispatch-readback-nvdec
           host-dx12p-rtwb-dispatch)
(host-does :compile host-dx12p-sign-dxil host-dx12p-shader-make host-dx12p-mesh-pipeline)
