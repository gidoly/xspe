;; nvnwork.lisp - the command buffer's other work (src/sys/nx/nvn/cmdwork.lisp), run through the 3D and copy
;; engines of src/isa/sm53.
;; SPDX-License-Identifier: GPL-3.0-or-later
;; The values to check by hand:
;;  - ClearColorui writes its four words as they are, then CLEAR_SURFACE for target 1 and the channels R and A
;;    (bits 2 and 5, target at bit 6: #x64);
;;  - ClearBuffer of 18 bytes fills 4 whole words and leaves the fifth;
;;  - ReportValue writes its word; ReportCounter of samples passed writes the address and SET_REPORT_SEMAPHORE_D
;;    report-only (2), pipeline all (#xF at bit 12), the report ZPASS_PIXEL_CNT64 at bit 23; a timestamp has
;;    report 0; ResetCounter of samples passed clears report value type 1;
;;  - DrawTexture of dst {10 20 74 52} and src {0 0 32 16} writes x0 #xA000, y0 #x14000, width #x40000, height
;;    #x20000 (12 fractional bits), du and dv 0.5 (frac #x80000000, int 0), sampler 3, texture 7; an empty
;;    destination writes nothing;
;;  - BeginTransformFeedback turns stream output on and starts the write pointers at 0, Pause turns it off,
;;    Resume on, End off;
;;  - CopyCommands runs the words of a command that is not submitted itself;
;;  - Downsample copies the whole of a 4x2 texture onto another;
;;  - each name resolves (no 0), and the work that is not run says so once.
(in-package :sys.nx.nvn)

(t-reset)

(defun put32s (at &rest vs) (loop for v in vs for i from 0 do (nw32 (+ at (* 4 i)) v)))
(defun regs (ch &rest ms) (mapcar (lambda (m) (mx-r3d ch m)) ms))
(defvar *t-clears* nil)
(defun dev.gpu.nvgpu::mx-event (ch kind)
  (when (= kind dev.gpu.nvgpu::+mx-event-clear+)
    (let ((gfx dev.gpu.nvgpu::*mx-gfx*))
      (push (list (gs attachment 0 address)
                  (gs color-target 0 format)
                  (gs clear x) (gs clear y)
                  (gs clear width) (gs clear height)
                  (gs clear write-mask)
                  (mx-r3d ch (mxr :3d set-color-clear-value 0))
                  (mx-r3d ch (mxr :3d set-color-clear-value 1))
                  (mx-r3d ch (mxr :3d set-color-clear-value 2))
                  (mx-r3d ch (mxr :3d set-color-clear-value 3))
                  (logior (ash (mx-r3d ch (mxr :3d set-zt-a)) 32)
                          (mx-r3d ch (mxr :3d set-zt-b)))
                  (mx-r3d ch (mxr :3d set-zt-format))
                  (mx-r3d ch (mxr :3d set-z-clear-value))
                  (mx-r3d ch (mxr :3d set-stencil-clear-value))
                  (mx-r3d ch (mxr :3d clear-surface)))
            *t-clears*)))
  nil)

(let* ((objs (t-setup-basic))
       (dev (first objs))
       (mp (second objs))
       (q (third objs))
       (cb (fourth objs))
       (ch (nvn-queue-channel q))
       (gva (nvn-memory-pool-get-buffer-address mp))
       (arr (+ +t-obj-base+ #x800))
       (handles (+ +t-obj-base+ #x900))
       (texb (+ +t-obj-base+ #xA00))
       (src-tex (+ +t-obj-base+ #xA80))
       (dst-tex (+ +t-obj-base+ #xB00)))
  ;; clears, reports, the texture draw, transform feedback
  (put32s (+ +t-pool-mem+ #x20000) 1 2 3 4 5)
  (nvn-cmd-begin-recording cb)
  (put32s arr #xFFFFFFFF 7 #x80000000 9)
  (nvn-cmd-clear-color cb 1 arr 9)
  (nvn-cmd-clear-buffer cb (+ gva #x20000) 18 #xDEADBEEF)
  (nvn-cmd-report-value cb #x1234 (+ gva #x21000))
  (nvn-cmd-report-counter cb 1 #x1200000040)
  (nvn-cmd-reset-counter cb 1)
  (put32s (+ arr #x20) (f32-bits 10.0) (f32-bits 20.0) (f32-bits 74.0) (f32-bits 52.0))
  (put32s (+ arr #x30) (f32-bits 0.0) (f32-bits 0.0) (f32-bits 32.0) (f32-bits 16.0))
  (nvn-cmd-draw-texture cb (logior (ash 3 20) 7) (+ arr #x20) (+ arr #x30))
  (put32s (+ arr #x40) (f32-bits 50.0) (f32-bits 20.0) (f32-bits 40.0) (f32-bits 52.0))
  (nvn-cmd-draw-texture cb 0 (+ arr #x40) (+ arr #x30))
  (nvn-cmd-transform-feedback cb 0)
  (nw64 handles (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q 1 handles)
  (nvn-queue-finish q)
  (t-check "clear colorui: values, surface"
           (regs ch (mxr :3d set-color-clear-value 0) (mxr :3d set-color-clear-value 1)
                 (mxr :3d set-color-clear-value 2) (mxr :3d set-color-clear-value 3) (mxr :3d clear-surface))
           '(#xFFFFFFFF 7 #x80000000 9 #x64))
  (t-check "clear buffer: 4 words of 18 bytes"
           (loop for i below 5 collect (nr32 (+ +t-pool-mem+ #x20000 (* 4 i))))
           '(#xDEADBEEF #xDEADBEEF #xDEADBEEF #xDEADBEEF 5))
  (t-check "report value" (nr32 (+ +t-pool-mem+ #x21000)) #x1234)
  (t-check "report counter: samples passed"
           (regs ch (mxr :3d set-report-semaphore-a) (mxr :3d set-report-semaphore-b)
                 (mxr :3d set-report-semaphore-d))
           (list #x12 #x40 (logior 2 (ash #xF 12) (ash (mxv :3d set-report-semaphore-d report zpass-pixel-cnt64) 23))))
  (format t "report zpass-pixel-cnt64: ~X~%" (mxv :3d set-report-semaphore-d report zpass-pixel-cnt64))
  (t-check "report of a timestamp, reset of samples passed" (list (nvn-counter-report 0) (mx-r3d ch (mxr :3d clear-report-value)))
           '(0 1))
  (t-check "draw texture"
           (regs ch (mxr :3d draw-texture-dst-x0) (mxr :3d draw-texture-dst-y0) (mxr :3d draw-texture-dst-width)
                 (mxr :3d draw-texture-dst-height) (mxr :3d draw-texture-dx-du-frac) (mxr :3d draw-texture-dx-du-int)
                 (mxr :3d draw-texture-dy-dv-frac) (mxr :3d draw-texture-dy-dv-int) (mxr :3d draw-texture-src-sampler)
                 (mxr :3d draw-texture-src-texture) (mxr :3d draw-texture-src-x0) (mxr :3d draw-texture-src-y0))
           '(#xA000 #x14000 #x40000 #x20000 #x80000000 0 #x80000000 0 3 7 0 0))
  (t-check "begin transform feedback: output, write pointer 3"
           (regs ch (mxr :3d set-stream-output) (mxr :3d set-stream-out-buffer-load-write-pointer 3))
           '(1 0))
  (nvn-cmd-begin-recording cb)
  (nvn-cmd-transform-feedback cb 2)
  (nw64 handles (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q 1 handles)
  (nvn-queue-finish q)
  (let ((paused (mx-r3d ch (mxr :3d set-stream-output))))
    (nvn-cmd-begin-recording cb)
    (nvn-cmd-transform-feedback cb 3)
    (nw64 handles (nvn-cmd-end-recording cb))
    (nvn-queue-submit-commands q 1 handles)
    (nvn-queue-finish q)
    (let ((resumed (mx-r3d ch (mxr :3d set-stream-output))))
      (nvn-cmd-begin-recording cb)
      (nvn-cmd-transform-feedback cb 1)
      (nw64 handles (nvn-cmd-end-recording cb))
      (nvn-queue-submit-commands q 1 handles)
      (nvn-queue-finish q)
      (t-check "pause, resume, end" (list paused resumed (mx-r3d ch (mxr :3d set-stream-output))) '(0 1 0))))

  ;; CopyCommands: command A is copied into B, and only B is submitted
  (nvn-cmd-begin-recording cb)
  (nvn-cmd-report-value cb #x55 (+ gva #x21020))
  (nw64 arr (nvn-cmd-end-recording cb))
  (nvn-cmd-begin-recording cb)
  (nvn-cmd-copy-commands cb 1 arr)
  (nw64 handles (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q 1 handles)
  (nvn-queue-finish q)
  (t-check "copy commands" (nr32 (+ +t-pool-mem+ #x21020)) #x55)

  ;; Downsample: two linear 4x2 RGBA8 textures
  (nvn-texture-builder-set-defaults texb)
  (nvn-texture-builder-set-device texb dev)
  (nvn-texture-builder-set-flags texb +nvn-tex-flag-linear+)
  (nvn-texture-builder-set-size-2d texb 4 2)
  (nvn-texture-builder-set-format texb #x25)
  (nvn-texture-builder-set-stride texb 16)
  (nvn-texture-builder-set-storage texb mp #x22000)
  (nvn-texture-initialize src-tex texb)
  (nvn-texture-builder-set-storage texb mp #x23000)
  (nvn-texture-initialize dst-tex texb)
  (dotimes (i 8) (nw32 (+ +t-pool-mem+ #x22000 (* 4 i)) (+ #x01010101 (* i #x10))))
  (nvn-cmd-begin-recording cb)
  (nvn-cmd-downsample cb src-tex 0 dst-tex 0)
  (nw64 handles (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q 1 handles)
  (nvn-queue-finish q)
  (t-check "downsample: the whole texture"
           (loop for i below 8 collect (nr32 (+ +t-pool-mem+ #x23000 (* 4 i))))
           (loop for i below 8 collect (+ #x01010101 (* i #x10))))

  ;; DownsampleTextureView: mip-level view scales dimensions down by 2^level
  (let ((ms-tex (+ +t-obj-base+ #x1700)) (md-tex (+ +t-obj-base+ #x1800))
        (ms-view (+ +t-obj-base+ #x1900)) (md-view (+ +t-obj-base+ #x1920)))
    (nvn-texture-builder-set-defaults texb)
    (nvn-texture-builder-set-device texb dev)
    (nvn-texture-builder-set-size-2d texb 8 4)
    (nvn-texture-builder-set-levels texb 2)
    (nvn-texture-builder-set-format texb #x25)
    (nvn-texture-builder-set-storage texb mp #x3A000)
    (nvn-texture-initialize ms-tex texb)
    (nvn-texture-builder-set-storage texb mp #x3C000)
    (nvn-texture-initialize md-tex texb)
    (nvn-zero ms-view 16)
    (nw8 ms-view 1)
    (nw8 (+ ms-view 2) 1)
    (nvn-zero md-view 16)
    (nw8 md-view 1)
    (nw8 (+ md-view 2) 1)
    (let ((sl-off (nvn-tex-level-offset #x25 0 0 8 4 1))
          (dl-off (nvn-tex-level-offset #x25 0 0 8 4 1)))
      (dotimes (i 512) (nw32 (+ +t-pool-mem+ #x3A000 (* 4 i)) #xCAFE0001))
      (dotimes (i 512) (nw32 (+ +t-pool-mem+ #x3C000 (* 4 i)) #x00000000))
      (nvn-cmd-begin-recording cb)
      (nvn-cmd-downsample cb ms-tex ms-view md-tex md-view)
      (nw64 handles (nvn-cmd-end-recording cb))
      (nvn-queue-submit-commands q 1 handles)
      (nvn-queue-finish q)
      (t-check "downsample view: mip 1 dimensions and level offset"
               (list (dev.gpu.nvgpu::reg-2d ch set-pixels-from-memory-dst-width)
                     (dev.gpu.nvgpu::reg-2d ch set-pixels-from-memory-dst-height)
                     (nr32 (+ +t-pool-mem+ #x3C000 dl-off)))
               (list 4 2 (nr32 (+ +t-pool-mem+ #x3A000 sl-off))))))

  ;; ClearTexture: mip/layer BGRA8 sub-region clear + RGBX8UI masked clear, preserving active targets & clear colour
  (let ((rt-b (+ +t-obj-base+ #x1000)) (rt-tex (+ +t-obj-base+ #x1100))
        (ct-tex (+ +t-obj-base+ #x1200)) (ct-view (+ +t-obj-base+ #x1300))
        (ct-reg (+ +t-obj-base+ #x1340)) (ct-rgba (+ +t-obj-base+ #x1380))
        (ui-tex (+ +t-obj-base+ #x1400)) (ds-tex (+ +t-obj-base+ #x1500))
        (rt-arr (+ +t-obj-base+ #x1600)))
    ;; RT: 128x64 RGBA8 at +0x30000
    (nvn-texture-builder-set-defaults rt-b)
    (nvn-texture-builder-set-device rt-b dev)
    (nvn-texture-builder-set-target rt-b +nvn-tex-target-2d+)
    (nvn-texture-builder-set-size-2d rt-b 128 64)
    (nvn-texture-builder-set-format rt-b #x25) ; RGBA8
    (nvn-texture-builder-set-storage rt-b mp #x24000)
    (nvn-texture-initialize rt-tex rt-b)
    ;; CT: 64x32 BGRA8 2-level 3-layer 2D-array at +0x28000 (view: mip 1 -> 32x16, min-layer 1)
    (nvn-texture-builder-set-defaults rt-b)
    (nvn-texture-builder-set-device rt-b dev)
    (nvn-texture-builder-set-target rt-b +nvn-tex-target-2d-array+)
    (nvn-texture-builder-set-size-3d rt-b 64 32 3)
    (nvn-texture-builder-set-levels rt-b 2)
    (nvn-texture-builder-set-format rt-b #x9A) ; BGRA8
    (nvn-texture-builder-set-storage rt-b mp #x28000)
    (nvn-texture-initialize ct-tex rt-b)
    ;; view: base level 1 (1 level), min layer 1 (2 layers)
    (nvn-zero ct-view 16)
    (nw8 ct-view 3)
    (nw8 (+ ct-view 2) 1)
    (nw8 (+ ct-view 3) 1)
    (nw16 (+ ct-view 6) 1)
    (nw16 (+ ct-view 8) 2)
    ;; RGBX8UI linear 16x8 texture at +0x38000
    (nvn-texture-builder-set-defaults rt-b)
    (nvn-texture-builder-set-device rt-b dev)
    (nvn-texture-builder-set-flags rt-b +nvn-tex-flag-linear+)
    (nvn-texture-builder-set-target rt-b +nvn-tex-target-2d+)
    (nvn-texture-builder-set-size-2d rt-b 16 8)
    (nvn-texture-builder-set-format rt-b #x6F) ; RGBX8UI
    (nvn-texture-builder-set-storage rt-b mp #x38000)
    (nvn-texture-initialize ui-tex rt-b)
    ;; Depth texture (DEPTH24_STENCIL8, cleared via SET_ZT_A / SET_Z_CLEAR_VALUE / SET_STENCIL_CLEAR_VALUE)
    (nvn-texture-builder-set-defaults rt-b)
    (nvn-texture-builder-set-device rt-b dev)
    (nvn-texture-builder-set-target rt-b +nvn-tex-target-2d+)
    (nvn-texture-builder-set-size-2d rt-b 16 16)
    (nvn-texture-builder-set-format rt-b #x35)
    (nvn-texture-builder-set-storage rt-b mp #x3C000)
    (nvn-texture-initialize ds-tex rt-b)

    (nw64 rt-arr rt-tex)
    (put32s ct-rgba (f32-bits 0.25) (f32-bits 0.5) (f32-bits 0.75) (f32-bits 1.0))
    (put32s (+ ct-rgba #x10) #x11 #x22 #x33 #x44)
    (put32s (+ ct-rgba #x20) (f32-bits 0.5) #x5A 0 0)
    (put32s ct-reg 4 2 0 16)
    (nw32 (+ ct-reg 16) 8)
    (nw32 (+ ct-reg 20) 2)
    (put32s (+ ct-reg #x20) 0 0 0 16)
    (nw32 (+ ct-reg #x30) 8)
    (nw32 (+ ct-reg #x34) 1)

    (nvn-cmd-begin-recording cb)
    (nvn-cmd-set-render-targets cb 1 rt-arr 0 0 0)
    (nvn-cmd-clear-color cb 0 (+ ct-rgba #x10) #xF)
    (setq *t-clears* nil)
    ;; record initial clear, then ClearTexture BGRA8 (2 slices), RGBX8UI (mask 5), and DEPTH24_STENCIL8 (mask 3)
    (nvn-cmd-clear-texture cb ct-tex ct-view ct-reg ct-rgba #xF)
    (nvn-cmd-clear-texture cb ui-tex 0 (+ ct-reg #x20) (+ ct-rgba #x10) #x5)
    (nvn-cmd-clear-texture cb ds-tex 0 (+ ct-reg #x20) (+ ct-rgba #x20) #x3)
    (nw64 handles (nvn-cmd-end-recording cb))
    (nvn-queue-submit-commands q 1 handles)
    (nvn-queue-finish q)
    (let* ((events (reverse *t-clears*))
           (rt-gva (nr64 (+ rt-tex +tex-gpu+)))
           (ct-gva (nr64 (+ ct-tex +tex-gpu+)))
           (ui-gva (nr64 (+ ui-tex +tex-gpu+)))
           (ds-gva (nr64 (+ ds-tex +tex-gpu+)))
           (lvl-off (nvn-tex-level-offset #x9A (nr32 (+ ct-tex +tex-flags+)) (nr8 (+ ct-tex +tex-bits+)) 64 32 1))
           (lay-sz (nvn-tex-layer-size #x9A (nr32 (+ ct-tex +tex-flags+)) (nr32 (+ ct-tex +tex-stride+))
                                       (nr8 (+ ct-tex +tex-bits+)) 64 32
                                       (max 1 (min 15 (nr32 (+ ct-tex +tex-levels+))))))
           (c1 (second events))
           (c2 (third events))
           (c3 (fourth events))
           (c4 (fifth events)))
      (t-check "clear texture: event count and slice addresses"
               (list (length events)
                     (= (first c1) (+ ct-gva lvl-off lay-sz))
                     (= (first c2) (+ ct-gva lvl-off (* 2 lay-sz)))
                     (= (first c3) ui-gva)
                     (= (nth 11 c4) ds-gva))
               '(5 t t t t))
      (t-check "clear texture: rect, mask and UI values"
               (list (third c1) (fourth c1) (fifth c1) (sixth c1) (seventh c1)
                     (> (second c1) 0) (> (second c3) 0) (seventh c3)
                     (nth 7 c3) (nth 8 c3) (nth 9 c3) (nth 10 c3))
               '(4 2 16 8 #xF t t 5 #x11 #x22 #x33 #x44))
      (t-check "clear texture: depth/stencil format, values, mask and zt-select restore"
               (list (nth 12 c4) (nth 13 c4) (nth 14 c4) (nth 15 c4)
                     (mx-r3d ch (mxr :3d set-zt-select)))
               (list #x14 (f32-bits 0.5) #x5A 3 0))
      (t-check "clear texture: MME shadow RAM restored RT and clear colour"
               (list (= (logior (ash (mx-r3d ch (mxr :3d set-color-target-a 0)) 32)
                                (mx-r3d ch (mxr :3d set-color-target-b 0)))
                        rt-gva)
                     (mx-r3d ch (mxr :3d set-color-target-width 0))
                     (mx-r3d ch (mxr :3d set-color-target-height 0))
                     (mx-r3d ch (mxr :3d set-color-target-format 0))
                     (mx-r3d ch (mxr :3d set-ct-select))
                     (mx-r3d ch (mxr :3d set-surface-clip-horizontal))
                     (mx-r3d ch (mxr :3d set-color-clear-value 0))
                     (mx-r3d ch (mxr :3d set-color-clear-value 3)))
               (list t 128 64 #xD5 1 (ash 128 16) #x11 #x44))))
  (t-check "timestamp top counter report/clear"
           (list (nvn-counter-report #x10) (nvn-counter-clear #x10)) '(0 0))
  (let ((w0 *nvn-words-written*))
    (nvn-cmd-clear-buffer 0 #x1000 16 #x1)
    (nvn-cmd-clear-buffer cb 0 16 #x1)
    (nvn-cmd-draw-texture 0 1 (+ +t-obj-base+ #x800) (+ +t-obj-base+ #x800))
    (nvn-cmd-report-counter cb 0 0)
    (nvn-cmd-report-value cb 1 0)
    (nvn-cmd-copy-commands cb 0 0)
    (nvn-cmd-copy-commands cb -1 (+ +t-obj-base+ #x900))
    (t-check "work null/empty guards emit nothing" *nvn-words-written* w0))
  (nvn-cmd-finalize cb)
  (nvn-queue-finalize q))

;; the names resolve, and the work that is not run says so once
(defun put-name (at s)
  (dotimes (i (length s)) (nw8 (+ at i) (char-code (char s i))))
  (nw8 (+ at (length s)) 0)
  at)
(defparameter *names*
  '("nvnCommandBufferClearColori" "nvnCommandBufferClearColorui" "nvnCommandBufferClearBuffer"
    "nvnCommandBufferClearTexture" "nvnCommandBufferClearTexturei" "nvnCommandBufferClearTextureui"
    "nvnCommandBufferDrawTexture" "nvnCommandBufferReportCounter" "nvnCommandBufferReportValue"
    "nvnCommandBufferResetCounter" "nvnCommandBufferBeginTransformFeedback" "nvnCommandBufferEndTransformFeedback"
    "nvnCommandBufferPauseTransformFeedback" "nvnCommandBufferResumeTransformFeedback"
    "nvnCommandBufferCopyCommands" "nvnCommandBufferDownsample" "nvnCommandBufferDownsampleTextureView"
    "nvnCommandBufferTiledDownsample" "nvnCommandBufferTiledDownsampleTextureView"
    "nvnCommandBufferDrawArraysIndirect" "nvnCommandBufferDrawElementsIndirect"
    "nvnCommandBufferMultiDrawArraysIndirectCount" "nvnCommandBufferMultiDrawElementsIndirectCount"
    "nvnCommandBufferDispatchComputeIndirect" "nvnCommandBufferDrawTransformFeedback"
    "nvnCommandBufferDrawMeshTasks" "nvnCommandBufferDrawMeshTasks3D" "nvnCommandBufferDrawMeshTasksIndirect"
    "nvnCommandBufferDrawMeshTasks3DIndirect" "nvnCommandBufferMultiDrawMeshTasksIndirect"
    "nvnCommandBufferMultiDrawMeshTasks3DIndirect" "nvnCommandBufferMultiDrawMeshTasksIndirectCount"
    "nvnCommandBufferMultiDrawMeshTasks3DIndirectCount" "nvnCommandBufferPushGraphicsConstants"
    "nvnCommandBufferPushComputeConstants" "nvnCommandBufferEvaluateDlss"
    "nvnCommandBufferBindAccelerationStructure" "nvnCommandBufferBuildAccelerationStructures"
    "nvnCommandBufferCompactAccelerationStructure"))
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

(dolist (n '("nvnCommandBufferDrawArraysIndirect" "nvnCommandBufferDrawElementsIndirect"
             "nvnCommandBufferDrawTransformFeedback" "nvnCommandBufferDrawMeshTasks"
             "nvnCommandBufferPushGraphicsConstants" "nvnCommandBufferEvaluateDlss"
             "nvnCommandBufferBuildAccelerationStructures"))
  (trap n (+ +t-obj-base+ #x400)))

;; Wave 6: MSAA 4x ClearTexture + Downsample (hook-trap) and null pool/queue safety checks
(let* ((objs (t-setup-basic))
       (dev (first objs))
       (mp (second objs))
       (q (third objs))
       (cb (fourth objs))
       (ch (nvn-queue-channel q))
       (gva (nvn-memory-pool-get-buffer-address mp))
       (tf-gva (+ gva #x39000))
       (tf-cpu (+ +t-pool-mem+ #x39000))
       (texb (+ +t-obj-base+ #xC00))
       (ms-tex (+ +t-obj-base+ #xC80))
       (rs-tex (+ +t-obj-base+ #xD00))
       (clr-reg (+ +t-obj-base+ #xD80))
       (rs-reg (+ +t-obj-base+ #xDA0))
       (rgba-bg (+ +t-obj-base+ #xDC0))
       (rgba-fg (+ +t-obj-base+ #xDD0))
       (out-buf (+ +t-pool-mem+ #x38000))
       (handles (+ +t-obj-base+ #xE00)))
  (nvn-texture-builder-set-defaults texb)
  (nvn-texture-builder-set-device texb dev)
  (nvn-texture-builder-set-target texb +nvn-tex-target-2d-ms+)
  (nvn-texture-builder-set-size-2d texb 16 8)
  (nvn-texture-builder-set-samples texb 4)
  (nvn-texture-builder-set-format texb #x25) ; RGBA8
  (nvn-texture-builder-set-storage texb mp #x24000)
  (nvn-texture-initialize ms-tex texb)

  (nvn-texture-builder-set-defaults texb)
  (nvn-texture-builder-set-device texb dev)
  (nvn-texture-builder-set-target texb +nvn-tex-target-2d+)
  (nvn-texture-builder-set-size-2d texb 16 8)
  (nvn-texture-builder-set-format texb #x25)
  (nvn-texture-builder-set-storage texb mp #x2C000)
  (nvn-texture-initialize rs-tex texb)

  ;; Populate 16x8 4x-MSAA (32x16 sample grid) ms-tex via CopyBufferToTexture with #xA0000000 | (sy << 8) | sx
  (dotimes (sy 16)
    (dotimes (sx 32)
      (nw32 (+ out-buf (* 4 (+ (* sy 32) sx))) (logior #xA0000000 (ash sy 8) sx))))
  (put32s clr-reg 0 0 0 16 8 1)
  (nvn-cmd-begin-recording cb)
  (nvn-cmd-copy-buffer-to-texture cb (+ (nvn-memory-pool-get-buffer-address mp) #x38000) ms-tex 0 clr-reg 0)
  (trap "nvnCommandBufferDownsample" cb ms-tex rs-tex)
  ;; Clear full 16x8 MSAA texture with bg=(16,32,48,64), then sub-rect (4,2,4,2) with fg=(200,150,100,255)
  (put32s rgba-bg (f32-bits (/ 16.0 255.0)) (f32-bits (/ 32.0 255.0)) (f32-bits (/ 48.0 255.0)) (f32-bits (/ 64.0 255.0)))
  (put32s rgba-fg (f32-bits (/ 200.0 255.0)) (f32-bits (/ 150.0 255.0)) (f32-bits (/ 100.0 255.0)) (f32-bits 1.0))
  (setq *t-clears* nil)
  (trap "nvnCommandBufferClearTexture" cb ms-tex 0 clr-reg rgba-bg #xF)
  (put32s rs-reg 4 2 0 4 2 1)
  (trap "nvnCommandBufferClearTexture" cb ms-tex 0 rs-reg rgba-fg #xF)
  (trap "nvnCommandBufferSetTexturePool" cb 0)
  (trap "nvnCommandBufferSetSamplerPool" cb 0)
  (nw64 handles (nvn-cmd-end-recording cb))
  (trap "nvnQueueSubmitCommands" q 1 handles)
  (trap "nvnQueueSubmitCommands" q #xFFFFFFFF handles)
  (nvn-queue-finish q)
  ;; Read resolved pixels back from 16x8 rs-tex
  (put32s rs-reg 0 0 0 16 8 1)
  (nvn-texture-texels rs-tex 0 rs-reg out-buf 0 0 0)
  (let ((px (lambda (x y) (nr32 (+ out-buf (* 4 (+ (* y 16) x))))))
        (bg-c (first (reverse *t-clears*)))
        (fg-c (second (reverse *t-clears*))))
    (t-check "MSAA 4x ClearTexture sample-scaled dimensions and rect"
             (list (fifth bg-c) (sixth bg-c) (third fg-c) (fourth fg-c) (fifth fg-c) (sixth fg-c))
             '(32 16 8 4 8 4))
    (t-check "MSAA 4x Downsample resolved pixels (0,0) (4,2) (7,3) (15,7)"
             (list (funcall px 0 0) (funcall px 4 2) (funcall px 7 3) (funcall px 15 7))
             (list (logior #xA0000000 (ash 1 8) 1)
                   (logior #xA0000000 (ash 5 8) 9)
                   (logior #xA0000000 (ash 7 8) 15)
                   (logior #xA0000000 (ash 15 8) 31))))
  ;; 2D MSAA array (3 layers) Downsample resolves all layers; DownsampleTextureView resolves layer subrange [1..2]
  (let ((msa-tex (+ +t-obj-base+ #x1A00))
        (rsa-tex (+ +t-obj-base+ #x1A80))
        (rsa-vtex (+ +t-obj-base+ #x1B00))
        (ms-view (+ +t-obj-base+ #x1B80))
        (rs-view (+ +t-obj-base+ #x1BA0))
        (a-reg (+ +t-obj-base+ #x1BC0))
        (gva (nvn-memory-pool-get-buffer-address mp)))
    (nvn-texture-builder-set-defaults texb)
    (nvn-texture-builder-set-device texb dev)
    (nvn-texture-builder-set-target texb +nvn-tex-target-2d-ms-array+)
    (nvn-texture-builder-set-size-3d texb 4 4 3)
    (nvn-texture-builder-set-samples texb 4)
    (nvn-texture-builder-set-format texb #x25)
    (nvn-texture-builder-set-storage texb mp #x24000)
    (nvn-texture-initialize msa-tex texb)

    (nvn-texture-builder-set-defaults texb)
    (nvn-texture-builder-set-device texb dev)
    (nvn-texture-builder-set-target texb +nvn-tex-target-2d-array+)
    (nvn-texture-builder-set-size-3d texb 4 4 3)
    (nvn-texture-builder-set-format texb #x25)
    (nvn-texture-builder-set-storage texb mp #x2C000)
    (nvn-texture-initialize rsa-tex texb)
    (nvn-texture-builder-set-storage texb mp #x30000)
    (nvn-texture-initialize rsa-vtex texb)

    ;; Fill 3 layers of 4x4 4x-MSAA (8x8 sample grid per layer) with distinct per-layer color #xB0 | layer
    (dotimes (l 3)
      (dotimes (sy 8)
        (dotimes (sx 8)
          (nw32 (+ out-buf (* 4 (+ (* l 64) (* sy 8) sx)))
                (logior #xB0000000 (ash (+ l 1) 16) (ash sy 8) sx)))))
    (put32s a-reg 0 0 0 4 4 3)
    (nvn-zero (+ +t-pool-mem+ #x2C000) #x8000)
    ;; Views selecting layers [1..2] (min-layer=1, num-layers=2)
    (nvn-zero ms-view 16) (nw8 ms-view 2) (nw16 (+ ms-view 6) 1) (nw16 (+ ms-view 8) 2)
    (nvn-zero rs-view 16) (nw8 rs-view 2) (nw16 (+ rs-view 6) 1) (nw16 (+ rs-view 8) 2)

    (nvn-cmd-begin-recording cb)
    (nvn-cmd-copy-buffer-to-texture cb (+ gva #x38000) msa-tex 0 a-reg 0)
    (trap "nvnCommandBufferDownsample" cb msa-tex rsa-tex)
    (trap "nvnCommandBufferDownsampleTextureView" cb msa-tex ms-view rsa-vtex rs-view)
    (nw64 handles (nvn-cmd-end-recording cb))
    (trap "nvnQueueSubmitCommands" q 1 handles)
    (nvn-queue-finish q)

    (nvn-zero out-buf (* 4 16 3))
    (nvn-texture-texels rsa-tex 0 a-reg out-buf 0 0 0)
    (t-check "MSAA 4x array Downsample all 3 layers (0,0)"
             (list (nr32 out-buf) (nr32 (+ out-buf (* 4 16))) (nr32 (+ out-buf (* 4 32))))
             (list (logior #xB0010000 (ash 1 8) 1)
                   (logior #xB0020000 (ash 1 8) 1)
                   (logior #xB0030000 (ash 1 8) 1)))

    (nvn-zero out-buf (* 4 16 3))
    (nvn-texture-texels rsa-vtex 0 a-reg out-buf 0 0 0)
    (t-check "MSAA 4x array DownsampleTextureView layers [1..2] only"
             (list (nr32 out-buf) (nr32 (+ out-buf (* 4 16))) (nr32 (+ out-buf (* 4 32))))
             (list 0
                   (logior #xB0020000 (ash 1 8) 1)
                   (logior #xB0030000 (ash 1 8) 1))))
  ;; 1D-array ClearTexture: height=1, region (y, height) remapped to layer (z, depth)
  (let ((t1d (+ +t-obj-base+ #x1A00))
        (r1d (+ +t-obj-base+ #x1A80)))
    (nvn-texture-builder-set-defaults texb)
    (nvn-texture-builder-set-device texb dev)
    (nvn-texture-builder-set-target texb +nvn-tex-target-1d-array+)
    (nvn-texture-builder-set-size-2d texb 32 4)
    (nvn-texture-builder-set-format texb #x25)
    (nvn-texture-builder-set-storage texb mp #x24000)
    (nvn-texture-initialize t1d texb)
    ;; x=4, y=1 (layer 1), z=0, w=16, h=2 (2 layers), d=1
    (put32s r1d 4 1 0 16 2 1)
    (setq *t-clears* nil)
    (nvn-cmd-begin-recording cb)
    (trap "nvnCommandBufferClearTexture" cb t1d 0 r1d rgba-fg #xF)
    (nw64 handles (nvn-cmd-end-recording cb))
    (trap "nvnQueueSubmitCommands" q 1 handles)
    (nvn-queue-finish q)
    (let* ((ev (reverse *t-clears*))
           (g0 (nr64 (+ t1d +tex-gpu+)))
           (lsz (nvn-tex-layer-size #x25 (nr32 (+ t1d +tex-flags+)) (nr32 (+ t1d +tex-stride+))
                                    (nr8 (+ t1d +tex-bits+)) 32 1))
           (c0 (first ev))
           (c1 (second ev)))
      (t-check "1D-array ClearTexture remaps (y,h)->(z,d) and clamps height=1"
               (list (length ev)
                     (= (first c0) (+ g0 lsz))
                     (= (first c1) (+ g0 (* 2 lsz)))
                     (third c0) (fourth c0) (fifth c0) (sixth c0))
               '(2 t t 4 0 16 1))))
  ;; Transform feedback control buffer + DrawTransformFeedback
  (nvn-cmd-begin-recording cb)
  (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d set-stream-out-control-stride 0) 16)
  (nvn-cmd-transform-feedback-ctl cb 0 tf-gva)
  (nw64 handles (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q 1 handles)
  (nvn-queue-finish q)
  (t-check "tfb begin writes stride and zeroes counters"
           (list (nr32 tf-cpu) (nr32 (+ tf-cpu 4)) (nr32 (+ tf-cpu 8))
                 (nr32 (+ tf-cpu 12)) (nr32 (+ tf-cpu 16)) (mx-r3d ch (mxr :3d set-stream-output)))
           '(16 0 0 0 0 1))
  (nvn-cmd-begin-recording cb)
  (nvn-cmd-transform-feedback-ctl cb 2 tf-gva)
  (nw64 handles (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q 1 handles)
  (nvn-queue-finish q)
  (put32s (+ tf-cpu 4) 96 32 64 128)
  (nvn-cmd-begin-recording cb)
  (nvn-cmd-transform-feedback-ctl cb 3 tf-gva)
  (nw64 handles (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q 1 handles)
  (nvn-queue-finish q)
  (t-check "tfb resume restores counters and enables output"
           (list (mx-r3d ch (mxr :3d set-stream-output))
                 (mx-r3d ch (mxr :3d set-stream-out-buffer-load-write-pointer 0))
                 (mx-r3d ch (mxr :3d set-stream-out-buffer-load-write-pointer 1))
                 (mx-r3d ch (mxr :3d set-stream-out-buffer-load-write-pointer 2))
                 (mx-r3d ch (mxr :3d set-stream-out-buffer-load-write-pointer 3)))
           '(1 96 32 64 128))
  (nvn-cmd-begin-recording cb)
  (nvn-cmd-transform-feedback-ctl cb 1 tf-gva)
  (nvn-cmd-draw-transform-feedback cb 4 tf-gva)
  (nw64 handles (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q 1 handles)
  (nvn-queue-finish q)
  (t-check "tfb end disables output and draw writes vertex count"
           (list (mx-r3d ch (mxr :3d set-stream-output))
                 (mx-r3d ch (mxr :3d set-vertex-array-start))
                 (mx-r3d ch (mxr :3d draw-vertex-array)))
           '(0 0 6))
  (nvn-cmd-begin-recording cb)
  (nvn-emit-1 cb +nvn-sub-3d+ (mxr :3d draw-vertex-array) 99)
  (nw64 handles (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q 1 handles)
  (nvn-queue-finish q)
  (put32s (+ tf-cpu 4) 12)
  (nvn-cmd-begin-recording cb)
  (nvn-cmd-draw-transform-feedback cb 4 tf-gva)
  (nw64 handles (nvn-cmd-end-recording cb))
  (nvn-queue-submit-commands q 1 handles)
  (nvn-queue-finish q)
  (t-check "tfb draw no-op when bytes < stride"
           (mx-r3d ch (mxr :3d draw-vertex-array)) 99)
  (let ((weak-p (lambda (sym)
                  (let ((d (assoc sym os.horizon.nn::*hook-decls* :test #'string=)))
                    (and d (getf (second d) :weak))))))
    (t-check "weak cmdbuf/state/debug hooks declared :weak t"
             (every weak-p
                    '("nvnCommandBufferInsertDebugMarker"
                      "nvnCommandBufferPushDebugGroupDynamic"
                      "nvnDeviceSetDebugLabel"
                      "nvnCommandBufferBindTexturesDeferred"
                      "nvnCommandBufferBindUniformBuffersDeferred"
                      "nvnCommandBufferSetRenderTargets"
                      "nvnCommandBufferClearColor"
                      "nvnCommandBufferClearDepthStencil"
                      "nvnCommandBufferCallCommands"
                      "nvnCommandBufferSetTexturePool"
                      "nvnCommandBufferSetSamplerPool"
                      "nvnMemoryPoolGetBufferAddress"
                      "nvnBufferGetAddress"
                      "nvnBlendStateSetDefaults"
                      "nvnVertexStreamStateSetDivisor"
                      "nvnCommandBufferClearColori"
                      "nvnCommandBufferClearColorui"
                      "nvnCommandBufferDrawArraysIndirect"
                      "nvnCommandBufferDrawElementsIndirect"
                      "nvnCommandBufferMultiDrawArraysIndirectCount"
                      "nvnCommandBufferMultiDrawElementsIndirectCount"))
             t)
    (t-check "strong hooks remain :weak nil"
             (notany weak-p
                     '("nvnDeviceGenerateDebugDomainId"
                       "nvnCommandBufferBindProgram"
                       "nvnCommandBufferEndRecording"
                       "nvnCommandBufferDispatchCompute"
                       "nvnCommandBufferDispatchComputeIndirect"
                       "nvnCommandBufferPushGraphicsConstants"
                       "nvnCommandBufferPushComputeConstants"))
             t))
  (nvn-cmd-finalize cb)
  (nvn-queue-finalize q)
  (nvn-device-finalize dev))
