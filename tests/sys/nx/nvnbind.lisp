;; nvnbind.lisp - the command buffer's binds (src/sys/nx/nvn/cmdbind.lisp, bank.lisp) and its dynamic state and
;; fields (cmdstate.lisp), run through the 3D engine of src/isa/sm53.
;; SPDX-License-Identifier: GPL-3.0-or-later
;; The values to check by hand:
;;  - the queue binds bank 0 and bank 2 of each graphics stage to its constant buffers 0 and 2, and names constant
;;    buffer 2 for the handles; bank 2 starts with the words 0 to 7, bank 0 with the point size 2047.9375 at 0x610;
;;  - a handle lands in bank 2 at 0x20 + 8 slot (combined textures), 0x168 + 8 slot (separate textures), 0x120 + 8 slot
;;    (images), 0x568 + 8 slot (separate samplers), low word first; a storage buffer's {address, size} in bank 0 at
;;    0x110 (vertex), 0x510 (fragment), 0x410 (geometry), 0x310 (compute) + 16 index;
;;  - a slot past bank 2's 0xA00 bytes and a bind of 33 handles write nothing;
;;  - the lists of uniform buffers, vertex buffers and transform feedback buffers set what the single binds set;
;;  - the viewports, scissors, depth ranges and swizzles from a first index, and the other dynamic state, in the 3D
;;    engine's registers; a list past the 16 viewports sets nothing;
;;  - the command buffer's fields come back through their getters, and each name resolves (no 0).
(in-package :sys.nx.nvn)

(t-reset)

(defun bank32 (stage bank off) (mx-read32 (+ (nvn-bank-gpu stage bank) off)))
(defun bank64 (stage bank off) (logior (bank32 stage bank off) (ash (bank32 stage bank (+ off 4)) 32)))
(defun cbaddr (ch grp slot) (aref dev.gpu.nvgpu::*mx-cb-addr* (+ (* ch 90) (* grp 18) slot)))
(defun put64s (at &rest vs) (loop for v in vs for i from 0 do (nw64 (+ at (* 8 i)) v)))
(defun put32s (at &rest vs) (loop for v in vs for i from 0 do (nw32 (+ at (* 4 i)) v)))

(let* ((objs (t-setup-basic))
       (q (third objs))
       (cb (fourth objs))
       (ch (nvn-queue-channel q))
       (arr (+ +t-obj-base+ #x800))
       (handles (+ +t-obj-base+ #x900)))
  ;; the queue's binds and the banks' first contents
  (nvn-queue-finish q)
  (t-check "banks bound: vertex 0 and 2, fragment 2, bindless slot"
           (list (= (cbaddr ch 0 0) (nvn-bank-gpu 0 0)) (= (cbaddr ch 0 2) (nvn-bank-gpu 0 2))
                 (= (cbaddr ch 4 2) (nvn-bank-gpu 1 2)) (mx-r3d ch (mxr :3d set-bindless-texture)))
           '(t t t 2))
  (t-check "bank 2 words 0..7, bank 0 point size" (list (bank32 1 2 0) (bank32 1 2 28) (bank32 0 0 #x610))
           (list 0 7 #x44FFFE00))

  ;; the binds of handles and storage buffers
  (nvn-cmd-begin-recording cb)
  (nvn-cmd-bind-handle cb +nvn-stage-vertex+ +bank2-tex+ 3 #x100000005)
  (put64s handles #x11 #x22 #x33)
  (nvn-cmd-bind-handles cb +nvn-stage-fragment+ +bank2-tex+ 1 2 handles 0)
  (nvn-cmd-bind-handles cb +nvn-stage-fragment+ +bank2-septex+ 0 3 handles 1)
  (nvn-cmd-bind-handles cb +nvn-stage-geometry+ +bank2-samp+ 4 1 handles 0)
  (nvn-cmd-bind-handle cb +nvn-stage-tess-eval+ +bank2-img+ 2 #xABCD)
  (nvn-cmd-bind-handle cb +nvn-stage-vertex+ +bank2-tex+ 400 #x77)
  (nvn-cmd-bind-handles cb +nvn-stage-vertex+ +bank2-tex+ 0 33 handles 0)
  (nvn-cmd-bind-storage-buffer cb +nvn-stage-geometry+ 2 #x123456789 #x400)
  (put64s arr #x2000000 #x80 #x3000000 #x100)
  (nvn-cmd-bind-storage-buffers cb +nvn-stage-compute+ 1 2 arr 0)
  ;; the lists of uniform, vertex and transform feedback buffers
  (nvn-cmd-bind-uniform-buffers cb +nvn-stage-fragment+ 1 2 arr 0)
  (nvn-cmd-bind-vertex-buffers cb 2 2 arr)
  (nvn-cmd-bind-vertex-buffers cb 15 2 arr)
  (nvn-cmd-bind-transform-feedback-buffers cb 1 2 arr)
  (nw64 (+ handles #x40) (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q 1 (+ handles #x40))
  (nvn-queue-finish q)
  (t-check "combined texture: vertex slot 3" (bank64 0 2 (+ #x20 24)) #x100000005)
  (t-check "combined textures: fragment slots 1 2" (list (bank64 1 2 #x28) (bank64 1 2 #x30)) '(#x11 #x22))
  (t-check "separate textures (deferred): fragment 0 1 2"
           (list (bank64 1 2 #x168) (bank64 1 2 #x170) (bank64 1 2 #x178)) '(#x11 #x22 #x33))
  (t-check "separate sampler: geometry slot 4" (bank64 2 2 (+ #x568 32)) #x11)
  (t-check "image: tess eval slot 2" (bank64 4 2 (+ #x120 16)) #xABCD)
  (t-check "vertex slot 0 untouched by the 33-handle bind" (bank64 0 2 #x20) 0)

  ;; bind-handle 6-word (24-byte) packet layout with lo(handle) at +0x10 and in-place patch replay
  (nvn-cmd-begin-recording cb)
  (let ((cmd-start (nr64 (+ cb +cb-cmd-cpu-cur+)))
        (gva (nvn-bank-gpu +nvn-stage-fragment+ 2))
        (slot-off (+ +bank2-tex+ (* 8 5))))
    (nvn-cmd-bind-handle cb +nvn-stage-fragment+ +bank2-tex+ 5 #x0123456789ABCDEF)
    (let ((cmd-bytes (- (nr64 (+ cb +cb-cmd-cpu-cur+)) cmd-start)))
      (nw64 (+ handles #x48) (nvn-cmd-end-recording cb))
      (t-check "bind-handle 6-word layout (lo at +0x10, hi at +0x14)"
               (list cmd-bytes
                     (nr32 (+ cmd-start #x00))
                     (nr32 (+ cmd-start #x04))
                     (nr32 (+ cmd-start #x08))
                     (nr32 (+ cmd-start #x0C))
                     (nr32 (+ cmd-start #x10))
                     (nr32 (+ cmd-start #x14)))
               (list 24
                     (pb-header +pb-increasing+ +nvn-sub-3d+ (mxr :3d set-constant-buffer-selector-b) 5)
                     (ldb (byte 8 32) gva)
                     (ldb (byte 32 0) gva)
                     slot-off
                     #x89ABCDEF
                     #x01234567))
      (nvn-queue-submit-commands q 1 (+ handles #x48))
      (nvn-queue-finish q)
      (t-check "bind-handle initial replay" (bank64 1 2 slot-off) #x0123456789ABCDEF)
      ;; patch 32-bit lo(handle) word at +0x10 in-place and replay the same command handle
      (nw32 (+ cmd-start #x10) #xCAFEBABE)
      (nvn-queue-submit-commands q 1 (+ handles #x48))
      (nvn-queue-finish q)
      (t-check "bind-handle in-place +0x10 patch replay preserves offset and neighbors"
               (list (bank64 1 2 slot-off)
                     (bank64 1 2 (- slot-off 8))
                     (bank64 1 2 (+ slot-off 8))
                     (mx-r3d ch (mxr :3d load-constant-buffer-offset)))
               (list #x01234567CAFEBABE 0 0 (+ slot-off 8)))))
  (t-check "storage buffer: geometry 2" (list (bank64 2 0 (+ #x410 32)) (bank32 2 0 (+ #x410 40)))
           (list #x123456789 #x400))
  (t-check "storage buffers: compute 1 2"
           (list (bank64 5 0 (+ #x310 16)) (bank32 5 0 (+ #x310 24)) (bank64 5 0 (+ #x310 32))
                 (bank32 5 0 (+ #x310 40)))
           (list #x2000000 #x80 #x3000000 #x100))
  (t-check "uniform buffers: fragment slots 4 5" (list (cbaddr ch 4 4) (cbaddr ch 4 5)) '(#x2000000 #x3000000))
  (t-check "vertex buffers 2 3, not 15 16"
           (list (mx-r3d ch (mxr :3d set-vertex-stream-a-location-b 2))
                 (mx-r3d ch (mxr :3d set-vertex-stream-a-location-b 3))
                 (mx-r3d ch (mxr :3d set-vertex-stream-a-location-b 15)))
           '(#x2000000 #x3000000 0))
  (t-check "stream out buffers 1 2: enable, address, size"
           (list (mx-r3d ch (mxr :3d set-stream-out-buffer-enable 1))
                 (mx-r3d ch (mxr :3d set-stream-out-buffer-address-b 1))
                 (mx-r3d ch (mxr :3d set-stream-out-buffer-size 1))
                 (mx-r3d ch (mxr :3d set-stream-out-buffer-address-b 2))
                 (mx-r3d ch (mxr :3d set-stream-out-buffer-size 2)))
           '(1 #x2000000 #x80 #x3000000 #x100))

  ;; the dynamic state
  (nvn-cmd-begin-recording cb)
  (put32s arr (f32-bits 10.0) (f32-bits 20.0) (f32-bits 300.0) (f32-bits 200.0)
          (f32-bits 0.0) (f32-bits 0.0) (f32-bits 64.0) (f32-bits 32.0))
  (nvn-cmd-set-viewports cb 1 2 arr)
  (nvn-cmd-set-viewports cb 15 2 arr)
  (put32s (+ arr #x40) 5 6 100 80)
  (nvn-cmd-set-scissors cb 2 1 (+ arr #x40))
  (put32s (+ arr #x60) (f32-bits 0.25) (f32-bits 0.75))
  (nvn-cmd-set-depth-ranges cb 3 1 (+ arr #x60))
  (put32s (+ arr #x80) 1 3 4 6)
  (nvn-cmd-set-viewport-swizzles cb 4 1 (+ arr #x80))
  (nvn-cmd-set-depth-bounds cb 1 (f32-bits 0.125) (f32-bits 0.5))
  (nvn-cmd-set-depth-clamp cb 1)
  (nvn-cmd-set-sample-mask cb #x1234F)
  (nvn-cmd-set-patch-size cb 3)
  (nvn-cmd-set-patch-size cb 40)
  (put32s (+ arr #xA0) (f32-bits 2.0) (f32-bits 3.0) (f32-bits 4.0) (f32-bits 5.0))
  (nvn-cmd-set-tess-levels cb (+ arr #xA0) 1)
  (nvn-cmd-set-tess-levels cb (+ arr #xA0) 0)
  (nvn-cmd-set-render-enable-conditional cb 1 #x1200000040)
  (nvn-cmd-set-subpixel-precision-bias cb 3 5)
  (nw64 (+ handles #x40) (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q 1 (+ handles #x40))
  (nvn-queue-finish q)
  (t-check "viewport 1: scale x y, offset x y, clip"
           (list (mx-r3d ch (mxr :3d set-viewport-scale-x 1)) (mx-r3d ch (mxr :3d set-viewport-scale-y 1))
                 (mx-r3d ch (mxr :3d set-viewport-offset-x 1)) (mx-r3d ch (mxr :3d set-viewport-offset-y 1))
                 (mx-r3d ch (mxr :3d set-viewport-clip-horizontal 1)) (mx-r3d ch (mxr :3d set-viewport-clip-vertical 1)))
           (list (f32-bits 150.0) (f32-bits 100.0) (f32-bits 160.0) (f32-bits 120.0)
                 (logior 10 (ash 300 16)) (logior 20 (ash 200 16))))
  (t-check "viewport 2: scale x, offset y; viewport 15 not set"
           (list (mx-r3d ch (mxr :3d set-viewport-scale-x 2)) (mx-r3d ch (mxr :3d set-viewport-offset-y 2))
                 (mx-r3d ch (mxr :3d set-viewport-scale-x 15)))
           (list (f32-bits 32.0) (f32-bits 16.0) 0))
  (t-check "scissor 2" (list (mx-r3d ch (mxr :3d set-scissor-enable 2)) (mx-r3d ch (mxr :3d set-scissor-horizontal 2))
                             (mx-r3d ch (mxr :3d set-scissor-vertical 2)))
           (list 1 (logior 5 (ash 105 16)) (logior 6 (ash 86 16))))
  (t-check "depth range 3 (-1..1 mode): scale z, offset z"
           (list (mx-r3d ch (mxr :3d set-viewport-scale-z 3)) (mx-r3d ch (mxr :3d set-viewport-offset-z 3)))
           (list (f32-bits 0.25) (f32-bits 0.5)))
  (t-check "swizzle 4: -x -y +z +w" (mx-r3d ch (mxr :3d set-viewport-coordinate-swizzle 4))
           (mxw :3d set-viewport-coordinate-swizzle (x neg-x) (y neg-y) (z pos-z) (w pos-w)))
  (t-check "depth bounds" (list (mx-r3d ch (mxr :3d set-depth-bounds-test)) (mx-r3d ch (mxr :3d set-depth-bounds-min))
                                (mx-r3d ch (mxr :3d set-depth-bounds-max)))
           (list 1 (f32-bits 0.125) (f32-bits 0.5)))
  (t-check "depth clamp" (mx-r3d ch (mxr :3d set-viewport-clip-control))
           (mxw :3d set-viewport-clip-control (pixel-min-z clamp) (pixel-max-z clamp) (geometry-clip frustum-xy-clip)))
  (t-check "sample masks" (list (mx-r3d ch (mxr :3d set-sample-mask-x0-y0)) (mx-r3d ch (mxr :3d set-sample-mask-x1-y1)))
           '(#x234F #x234F))
  (t-check "patch size 3 (40 ignored)" (mx-r3d ch (mxr :3d set-patch)) 3)
  (t-check "tessellation levels: outer 0 3, inner 0 1"
           (list (mx-r3d ch (mxr :3d set-tessellation-lod-u0-or-density)) (mx-r3d ch (mxr :3d set-tessellation-lod-v1))
                 (mx-r3d ch (mxr :3d set-tg-lod-interior-u)) (mx-r3d ch (mxr :3d set-tg-lod-interior-v)))
           (list (f32-bits 2.0) (f32-bits 5.0) (f32-bits 2.0) (f32-bits 3.0)))
  (t-check "render enable: if not equal at 0x1200000040"
           (list (mx-r3d ch (mxr :3d set-render-enable-a)) (mx-r3d ch (mxr :3d set-render-enable-b))
                 (mx-r3d ch (mxr :3d set-render-enable-c)))
           (list #x12 #x40 (mxv :3d set-render-enable-c mode render-if-not-equal)))
  (t-check "subpixel precision bias: viewports 0 and 15"
           (list (mx-r3d ch (mxr :3d set-viewport-increase-snap-grid-precision 0))
                 (mx-r3d ch (mxr :3d set-viewport-increase-snap-grid-precision 15)))
           '(#x503 #x503))

  (nvn-cmd-finalize cb)
  (nvn-queue-finalize q))

;; the names resolve, and a few run through the hook trap
(defun put-name (at s)
  (dotimes (i (length s)) (nw8 (+ at i) (char-code (char s i))))
  (nw8 (+ at (length s)) 0)
  at)
(defparameter *names*
  '("nvnCommandBufferBindImage" "nvnCommandBufferBindImages" "nvnCommandBufferBindImagesDeferred"
    "nvnCommandBufferBindSeparateSampler" "nvnCommandBufferBindSeparateSamplers"
    "nvnCommandBufferBindSeparateSamplersDeferred" "nvnCommandBufferBindSeparateTexture"
    "nvnCommandBufferBindSeparateTextures" "nvnCommandBufferBindSeparateTexturesDeferred"
    "nvnCommandBufferBindStorageBuffer" "nvnCommandBufferBindStorageBuffers"
    "nvnCommandBufferBindStorageBuffersDeferred" "nvnCommandBufferBindTexture" "nvnCommandBufferBindTextures"
    "nvnCommandBufferBindTexturesDeferred" "nvnCommandBufferBindTransformFeedbackBuffer"
    "nvnCommandBufferBindTransformFeedbackBuffers" "nvnCommandBufferBindUniformBuffers"
    "nvnCommandBufferBindUniformBuffersDeferred" "nvnCommandBufferBindVertexBuffers"
    "nvnCommandBufferSetViewports" "nvnCommandBufferSetScissors" "nvnCommandBufferSetDepthRanges"
    "nvnCommandBufferSetViewportSwizzles" "nvnCommandBufferSetDepthBounds" "nvnCommandBufferSetDepthClamp"
    "nvnCommandBufferSetSampleMask" "nvnCommandBufferSetProvokingVertexMode" "nvnCommandBufferSetPatchSize"
    "nvnCommandBufferSetInnerTessellationLevels" "nvnCommandBufferSetOuterTessellationLevels"
    "nvnCommandBufferSetRenderEnable" "nvnCommandBufferSetRenderEnableConditional"
    "nvnCommandBufferSetConservativeRasterEnable" "nvnCommandBufferSetConservativeRasterDilate"
    "nvnCommandBufferSetSubpixelPrecisionBias" "nvnCommandBufferBindCoverageModulationTable"
    "nvnCommandBufferBindShadingRateImage" "nvnCommandBufferShadingRateImagePalette"
    "nvnCommandBufferSetShadingRatePaletteMode" "nvnCommandBufferSetProgramSubroutines"
    "nvnCommandBufferSetGeometryProcessingMode" "nvnCommandBufferSetColorReductionEnable"
    "nvnCommandBufferSetColorReductionThresholds" "nvnCommandBufferSetZCullZF32CompressionEnable"
    "nvnCommandBufferOverrideSubtileSize" "nvnCommandBufferResolveDepthBuffer"
    "nvnCommandBufferSetStencilCullCriteria" "nvnCommandBufferSaveZCullData" "nvnCommandBufferRestoreZCullData"
    "nvnCommandBufferSetShaderScratchMemory" "nvnCommandBufferSetComputeWorkloadPriority"
    "nvnCommandBufferSetTiledCacheAction" "nvnCommandBufferSetTiledCacheTileSize"
    "nvnCommandBufferSetRecordingMode" "nvnCommandBufferSetComputeOverlapMode" "nvnCommandBufferDiscardColor"
    "nvnCommandBufferDiscardDepthStencil" "nvnCommandBufferIsRecording" "nvnCommandBufferSetCopyRowStride"
    "nvnCommandBufferSetCopyImageStride" "nvnCommandBufferGetCopyRowStride" "nvnCommandBufferGetCopyImageStride"
    "nvnCommandBufferSetMemoryCallback" "nvnCommandBufferSetMemoryCallbackData"
    "nvnCommandBufferGetMemoryCallback" "nvnCommandBufferGetMemoryCallbackData"
    "nvnCommandBufferSetCommandMemoryCallbackEnabled" "nvnCommandBufferSetControlMemoryCallbackEnabled"))
(defun lookup (name) (nvn-device-get-proc-address 0 (put-name (+ +t-obj-base+ #xF000) name)))
(let ((zero (remove-if-not (lambda (n) (= (lookup n) 0)) *names*)))
  (format t "lookups: ~D names, ~D give 0~{ ~A~}~%" (length *names*) (length zero) zero))

(defun trap (name &rest args)
  "call the stub that NAME's lookup gave, with ARGS in X0.., from 0x400000 -> X0"
  (let ((cpu (make-a64)) (stub (lookup name)))
    (loop for a in args for i from 0 do (setf (aref (a64-x cpu) i) a))
    (setf (aref (a64-x cpu) 30) #x400000)
    (hook-trap cpu (ldb (byte 16 5) (nr32 stub)))
    (aref (a64-x cpu) 0)))

(let ((cb (+ +t-obj-base+ #xA00)))
  (nvn-cmd-initialize cb 0)
  (trap "nvnCommandBufferSetCopyRowStride" cb 4096)
  (trap "nvnCommandBufferSetCopyImageStride" cb #xFFFFFFFFFFFFFFF0)
  (trap "nvnCommandBufferSetMemoryCallback" cb #x8000123)
  (trap "nvnCommandBufferSetMemoryCallbackData" cb #x9000456)
  (trap "nvnCommandBufferSetControlMemoryCallbackEnabled" cb 0)
  (t-check "trap: row stride, image stride (-16), callback, data, switches, recording"
           (list (trap "nvnCommandBufferGetCopyRowStride" cb) (trap "nvnCommandBufferGetCopyImageStride" cb)
                 (trap "nvnCommandBufferGetMemoryCallback" cb) (trap "nvnCommandBufferGetMemoryCallbackData" cb)
                 (nr32 (+ cb +cb-callback-on+)) (trap "nvnCommandBufferIsRecording" cb))
           (list 4096 #xFFFFFFFFFFFFFFF0 #x8000123 #x9000456 1 0))
  (nvn-cmd-begin-recording cb)
  (t-check "trap: recording" (trap "nvnCommandBufferIsRecording" cb) 1)
  (let ((arr (+ +t-obj-base+ #x800)))
    (nvn-cmd-bind-uniform-buffer cb +nvn-stage-compute+ 1 #x4000000 #x200)
    (put64s arr #x5000000 #x100 #x6000000 #x80)
    (nvn-cmd-bind-uniform-buffers cb +nvn-stage-compute+ 3 2 arr 0)
    (t-check "compute UBO tracking (slots 1, 3, 4)"
             (list (nvn-comp-ubo-addr cb 1) (nvn-comp-ubo-size cb 1)
                   (nvn-comp-ubo-addr cb 3) (nvn-comp-ubo-size cb 3)
                   (nvn-comp-ubo-addr cb 4) (nvn-comp-ubo-size cb 4))
             '(#x4000000 #x200 #x5000000 #x100 #x6000000 #x80))))

;; hook-trap negative & overflow s32 tests for SetViewport / SetScissor / SetScissors
(let* ((objs (t-setup-basic))
       (dev (first objs))
       (q (third objs))
       (cb (fourth objs))
       (ch (nvn-queue-channel q))
       (handles (+ +t-obj-base+ #x980))
       (sc (+ +t-obj-base+ #x9A0)))
  (nvn-cmd-begin-recording cb)
  ;; Negative width (-1529350900 = 0xFFFFFFFFA4D7E9CC in X3) through hook-trap
  (trap "nvnCommandBufferSetViewport" cb 0 0 (wrap 64 -1529350900) 720)
  (nw64 (+ handles #x40) (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q 1 (+ handles #x40))
  (nvn-queue-finish q)
  (t-check "hook-trap SetViewport negative w"
           (list (mx-r3d ch (mxr :3d set-viewport-clip-horizontal 0))
                 (mx-r3d ch (mxr :3d set-viewport-clip-vertical 0)))
           (list 0 (ash 720 16)))

  (nvn-cmd-begin-recording cb)
  (trap "nvnCommandBufferSetViewport" cb (wrap 64 -10) (wrap 64 -20) 100 200)
  (trap "nvnCommandBufferSetScissor" cb (wrap 64 -10) (wrap 64 -20) (wrap 64 -50) 40)
  (nw64 (+ handles #x40) (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q 1 (+ handles #x40))
  (nvn-queue-finish q)
  (t-check "hook-trap SetViewport/SetScissor negative origin & extent"
           (list (mx-r3d ch (mxr :3d set-viewport-clip-horizontal 0))
                 (mx-r3d ch (mxr :3d set-viewport-clip-vertical 0))
                 (mx-r3d ch (mxr :3d set-scissor-horizontal 0))
                 (mx-r3d ch (mxr :3d set-scissor-vertical 0)))
           (list (ash 100 16) (ash 200 16) 0 (ash 20 16)))

  (nvn-cmd-begin-recording cb)
  (trap "nvnCommandBufferSetViewport" cb 100 200 70000 80000)
  (trap "nvnCommandBufferSetScissor" cb #x70000000 (wrap 64 -2000000000) #x70000000 (wrap 64 -2000000000))
  (put32s sc #x70000000 (wrap 32 -2000000000) #x70000000 (wrap 32 -2000000000))
  (trap "nvnCommandBufferSetScissors" cb 1 1 sc)
  (nw64 (+ handles #x40) (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q 1 (+ handles #x40))
  (nvn-queue-finish q)
  (t-check "hook-trap SetViewport/SetScissor/SetScissors s32 overflow & 16-bit end clamp"
           (list (mx-r3d ch (mxr :3d set-viewport-clip-horizontal 0))
                 (mx-r3d ch (mxr :3d set-viewport-clip-vertical 0))
                 (mx-r3d ch (mxr :3d set-scissor-horizontal 0))
                 (mx-r3d ch (mxr :3d set-scissor-vertical 0))
                 (mx-r3d ch (mxr :3d set-scissor-horizontal 1))
                 (mx-r3d ch (mxr :3d set-scissor-vertical 1)))
           (list (logior 100 (ash (- #xFFFF 100) 16))
                 (logior 200 (ash (- #xFFFF 200) 16))
                 (logior #xFFFF (ash #xFFFF 16))
                 0
                 (logior #xFFFF (ash #xFFFF 16))
                 0))
  ;; Wave 6: null-pointer / negative-count bind/RT guards through hook-trap
  (let ((w-before *nvn-words-written*))
    (trap "nvnCommandBufferBindTextures" cb +nvn-stage-fragment+ 0 2 0)
    (trap "nvnCommandBufferBindStorageBuffers" cb +nvn-stage-fragment+ 0 2 0)
    (trap "nvnCommandBufferBindUniformBuffers" cb +nvn-stage-fragment+ 0 2 0)
    (trap "nvnCommandBufferBindVertexBuffers" cb 0 2 0)
    (trap "nvnCommandBufferBindTransformFeedbackBuffers" cb 0 2 0)
    (trap "nvnCommandBufferBindVertexAttribState" cb 2 0)
    (trap "nvnCommandBufferBindVertexStreamState" cb 2 0)
    (t-check "null array bind hook-traps emit nothing" *nvn-words-written* w-before)
    (trap "nvnCommandBufferSetRenderTargets" cb 2 0 0 0 0)
    (t-check "null colors SetRenderTargets emits only CT/ZT unbind" (- *nvn-words-written* w-before) 2))

  ;; Deferred binds read guest handle/range arrays at submit time, after recording ends
  (let ((d-handles (+ +t-obj-base+ #xA00))
        (d-ssbo (+ +t-obj-base+ #xA40))
        (d-ubo (+ +t-obj-base+ #xA80))
        (d-hdr (+ +t-obj-base+ #xAC0)))
    (put64s d-handles #x111 #x222)
    (put64s d-ssbo #x7100000 #x40)
    (put64s d-ubo #x7200000 #x100)
    (nvn-cmd-begin-recording cb)
    (trap "nvnCommandBufferBindSeparateTexturesDeferred" cb +nvn-stage-fragment+ 1 2 d-handles)
    (trap "nvnCommandBufferBindStorageBuffersDeferred" cb +nvn-stage-vertex+ 3 1 d-ssbo)
    (trap "nvnCommandBufferBindUniformBuffersDeferred" cb +nvn-stage-vertex+ 2 1 d-ubo)
    (nw64 d-hdr (nvn-cmd-end-recording cb))
    (t-check "deferred binds untouched before submit"
             (list (bank64 1 2 (+ #x168 8)) (bank64 0 0 (+ #x110 48)) (cbaddr ch 0 5))
             '(#x22 0 0))
    (put64s d-handles #x991 #x992)
    (put64s d-ssbo #x8100000 #x80)
    (put64s d-ubo #x8200000 #x200)
    (nvn-queue-submit-commands q 1 d-hdr)
    (nvn-queue-finish q)
    (t-check "deferred binds observe post-record guest updates at submit"
             (list (bank64 1 2 (+ #x168 8)) (bank64 1 2 (+ #x168 16))
                   (bank64 0 0 (+ #x110 48)) (bank32 0 0 (+ #x110 56))
                   (cbaddr ch 0 5))
             '(#x991 #x992 #x8100000 #x80 #x8200000)))

  ;; Deferred compute UBO bind + GM20B/GA10F coverage modulation table
  (let ((c-ubo (+ +t-obj-base+ #xB00))
        (c-hdr (+ +t-obj-base+ #xB40))
        (tir (+ +t-obj-base+ #xB80)))
    (put64s c-ubo #x7400000 #x100)
    (dotimes (i 16) (nw32 (+ tir (* 4 i)) (f32-bits 0.0)))
    (nw32 (+ tir 4) (f32-bits 0.5))
    (nw32 (+ tir 8) (f32-bits 1.0))
    (nw32 (+ tir 12) (f32-bits 0.25))
    (nvn-cmd-begin-recording cb)
    (trap "nvnCommandBufferBindUniformBuffersDeferred" cb +nvn-stage-compute+ 0 1 c-ubo)
    (trap "nvnCommandBufferBindCoverageModulationTable" cb tir)
    (nw64 c-hdr (nvn-cmd-end-recording cb))
    (put64s c-ubo #x8400000 #x400)
    (nvn-queue-submit-commands q 1 c-hdr)
    (nvn-queue-finish q)
    (let ((tir-fn1 (mx-r3d ch (mxr :3d set-tir-modulation-function)))
          (tir-w0 (mx-r3d ch (mxr :3d set-tir-modulation-coefficient-table 0))))
      (nvn-cmd-begin-recording cb)
      (trap "nvnCommandBufferBindCoverageModulationTable" cb 0)
      (nw64 c-hdr (nvn-cmd-end-recording cb))
      (nvn-queue-submit-commands q 1 c-hdr)
      (nvn-queue-finish q)
      (t-check "deferred compute UBO reads post-record range and writes bank 0"
               (list (nvn-comp-ubo-addr cb 0) (nvn-comp-ubo-size cb 0)
                     (bank64 5 0 #x210) (bank32 5 0 #x218))
               '(#x8400000 #x400 #x8400000 #x400))
      (t-check "coverage modulation table writes TIR coeffs and toggles linear/table"
               (list tir-fn1 tir-w0 (mx-r3d ch (mxr :3d set-tir-modulation-function)))
               (list 1 (logior 0 (ash 128 8) (ash 255 16) (ash 64 24)) 0))))

  ;; Shader scratch memory, ZCull criteria/storage/discard, tiled cache barrier, and blend-opt control
  (let* ((s-hdr (+ +t-obj-base+ #xC00))
         (mp (second objs))
         (mp-gva (nvn-memory-pool-get-buffer-address mp))
         (sc-gva (+ mp-gva #x8000)))
    (nvn-cmd-begin-recording cb)
    (trap "nvnCommandBufferSetShaderScratchMemory" cb mp #x8000 #x10000)
    (trap "nvnCommandBufferSetStencilCullCriteria" cb 3 #x5A #xFF)
    (trap "nvnCommandBufferSaveZCullData" cb (+ mp-gva #x18000) #x4000)
    (trap "nvnCommandBufferDiscardDepthStencil" cb)
    (trap "nvnCommandBufferSetTiledCacheAction" cb 2)
    (trap "nvnCommandBufferSetColorReductionEnable" cb 1)
    (nw64 s-hdr (nvn-cmd-end-recording cb))
    (nvn-queue-submit-commands q 1 s-hdr)
    (nvn-queue-finish q)
    (t-check "shader scratch memory sets 3D local memory base and size"
             (list (= (logior (ash (mx-r3d ch (mxr :3d set-shader-local-memory-a)) 32)
                              (mx-r3d ch (mxr :3d set-shader-local-memory-b)))
                      sc-gva)
                   (mx-r3d ch (mxr :3d set-shader-local-memory-d)))
             '(t #x10000))
    (t-check "ZCull criteria, storage, discard and blend-opt control"
             (list (mx-r3d ch (mxr :3d set-zcull-criterion))
                   (= (logior (ash (mx-r3d ch (mxr :3d set-zcull-storage-a)) 32)
                              (mx-r3d ch (mxr :3d set-zcull-storage-b)))
                      (+ mp-gva #x18000))
                   (= (logior (ash (mx-r3d ch (mxr :3d set-zcull-storage-c)) 32)
                              (mx-r3d ch (mxr :3d set-zcull-storage-d)))
                      (+ mp-gva #x1BFFF))
                   (mx-r3d ch (mxr :3d clear-zcull-region))
                   (mx-r3d ch (mxr :3d set-blend-opt-control)))
             (list (logior 2 (ash #x5A 16) (ash #xFF 24)) t t #x11 1)))

  ;; Maxwell NVN control-section transform feedback metadata -> stream-out control & layout-select
  (let* ((dev (first objs))
         (x-prog (+ +t-obj-base+ #x1000))
         (x-data (+ +t-obj-base+ #x1100))
         (x-ctrl (+ +t-obj-base+ #x1200))
         (x-hdr (+ +t-obj-base+ #x1B00))
         (mp (second objs))
         (code-gva (nvn-memory-pool-get-buffer-address mp)))
    (nvn-zero x-ctrl #x800)
    (nw32 x-ctrl +nvn-ctrl-magic+)
    (nw32 (+ x-ctrl 4) +nvn-ctrl-ver+)
    (nw32 (+ x-ctrl 8) 8)
    (nw32 (+ x-ctrl +nvn-ctrl-cb+) #x100)
    (nw32 (+ x-ctrl +nvn-ctrl-size+) #x200)
    (nw32 (+ x-ctrl +nvn-ctrl-off+) #x30)
    (nw32 (+ x-ctrl +nvn-ctrl-stage+) +nvn-stage-vertex+)
    (nw8 (+ x-ctrl +nvn-ctrl-xfb-flag+) 1)
    ;; buffer 0: stride 24 (6 comps), stream 0, loc 0 xyz (#x1C..#x1E) + loc 32 xyz (#x20..#x22)
    (nw16 (+ x-ctrl +nvn-ctrl-xfb-stride+) 24)
    (nw8 (+ x-ctrl +nvn-ctrl-xfb-stream+) 0)
    (nw8 (+ x-ctrl +nvn-ctrl-xfb-groups+) 2)
    (nw8 (+ x-ctrl +nvn-ctrl-xfb-loc+) 0)
    (nw8 (+ x-ctrl +nvn-ctrl-xfb-start+) 0)
    (nw8 (+ x-ctrl +nvn-ctrl-xfb-count+) 3)
    (nw8 (+ x-ctrl +nvn-ctrl-xfb-loc+ 1) 32)
    (nw8 (+ x-ctrl +nvn-ctrl-xfb-start+ 1) 0)
    (nw8 (+ x-ctrl +nvn-ctrl-xfb-count+ 1) 3)
    ;; buffer 1: stride 8 (2 comps), stream 1, skip (#xFF) + loc 33 y (#x25)
    (nw16 (+ x-ctrl +nvn-ctrl-xfb-stride+ 2) 8)
    (nw8 (+ x-ctrl +nvn-ctrl-xfb-stream+ 1) 1)
    (nw8 (+ x-ctrl +nvn-ctrl-xfb-groups+ 1) 2)
    (nw8 (+ x-ctrl +nvn-ctrl-xfb-loc+ #x80) #xFF)
    (nw8 (+ x-ctrl +nvn-ctrl-xfb-start+ #x80) 0)
    (nw8 (+ x-ctrl +nvn-ctrl-xfb-count+ #x80) 1)
    (nw8 (+ x-ctrl +nvn-ctrl-xfb-loc+ #x81) 33)
    (nw8 (+ x-ctrl +nvn-ctrl-xfb-start+ #x81) 1)
    (nw8 (+ x-ctrl +nvn-ctrl-xfb-count+ #x81) 1)
    (put64s x-data code-gva x-ctrl)
    (nvn-program-initialize x-prog dev)
    (let ((set-ok (nvn-program-set-shaders x-prog 1 x-data)))
      (nvn-cmd-begin-recording cb)
      (nvn-cmd-bind-program cb x-prog +nvn-stage-vertex-bit+)
      (nw64 x-hdr (nvn-cmd-end-recording cb))
      (nvn-queue-submit-commands q 1 x-hdr)
      (nvn-queue-finish q)
      (let ((bound (list set-ok
                         (mx-r3d ch (mxr :3d set-stream-out-control-stream 0))
                         (mx-r3d ch (mxr :3d set-stream-out-control-component-count 0))
                         (mx-r3d ch (mxr :3d set-stream-out-control-stride 0))
                         (mx-r3d ch (mxr :3d set-stream-out-layout-select 0))
                         (mx-r3d ch (+ (mxr :3d set-stream-out-layout-select 0) 1))
                         (mx-r3d ch (mxr :3d set-stream-out-control-stream 1))
                         (mx-r3d ch (mxr :3d set-stream-out-control-component-count 1))
                         (mx-r3d ch (mxr :3d set-stream-out-control-stride 1))
                         (mx-r3d ch (+ (mxr :3d set-stream-out-layout-select 0) 32)))))
        ;; fragment-only bind must keep active VS XFB layout
        (nvn-cmd-begin-recording cb)
        (nvn-cmd-bind-program cb 0 +nvn-stage-fragment-bit+)
        (nw64 x-hdr (nvn-cmd-end-recording cb))
        (nvn-queue-submit-commands q 1 x-hdr)
        (nvn-queue-finish q)
        (let ((kept-stride (mx-r3d ch (mxr :3d set-stream-out-control-stride 0))))
          ;; unbinding VS must zero stride and component count
          (nvn-cmd-begin-recording cb)
          (nvn-cmd-bind-program cb 0 +nvn-stage-vertex-bit+)
          (nw64 x-hdr (nvn-cmd-end-recording cb))
          (nvn-queue-submit-commands q 1 x-hdr)
          (nvn-queue-finish q)
          (t-check "XFB layout metadata emitted on bind, preserved across FS bind, cleared on VS unbind"
                   (list bound kept-stride
                         (mx-r3d ch (mxr :3d set-stream-out-control-stride 0))
                         (mx-r3d ch (mxr :3d set-stream-out-control-component-count 0))
                         (mx-r3d ch (mxr :3d set-stream-out-control-stride 1))
                         (mx-r3d ch (mxr :3d set-stream-out-control-component-count 1)))
                   '((1 0 6 24 #x201E1D1C #x00002221 1 2 8 #x000025FF) 24 0 0 0 0))))
      (nvn-program-finalize x-prog)))

  (nvn-cmd-finalize cb)
  (nvn-queue-finalize q)
  (nvn-device-finalize dev))
