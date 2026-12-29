;; NVN queue, command buffer, CallCommands, Barrier, and Texture/SamplerPool tests:
;; verifies the exact Maxwell methods written through the puller.
(in-package :sys.nx.nvn)

;; intercept engine calls after Maxwell's dispatch so we can inspect exact (sub class method value);
;; disable bulk burst shortcuts so multi-word 3D/Compute bursts route through maxwell-method too.
(defun dev.gpu.nvgpu::maxwell-method (ch sub class method value last)
  (declare (ignore ch last))
  (setq *t-calls* (append *t-calls* (list (list sub class method value))))
  nil)
(defun dev.gpu.nvgpu::mx-burst-pool (ch cls m mode pool-idx n ends-header)
  (declare (ignore ch cls m mode pool-idx n ends-header))
  0)
(defun dev.gpu.nvgpu::mx-burst-pa (ch cls m mode src-pa n ends-header)
  (declare (ignore ch cls m mode src-pa n ends-header))
  0)

(t-reset)

(let* ((objs (t-setup-basic))
       (dev (first objs))
       (mp (second objs))
       (q (third objs))
       (cb (fourth objs))
       (ch (nvn-queue-channel q))
       (tp (+ +t-obj-base+ #x600))
       (sp (+ +t-obj-base+ #x640))
       (handles (+ +t-obj-base+ #x700)))
  ;; QueueInitialize bound all 5 subchannels and wrote window origin & z-clip
  (t-check "subchannels bound"
           (list (mx-sub-class ch 0) (mx-sub-class ch 1) (mx-sub-class ch 2)
                 (mx-sub-class ch 3) (mx-sub-class ch 4))
           (list +class-3d+ +class-compute+ +class-i2m+ +class-2d+ +class-dma+))
  (t-check "init SET_WINDOW_ORIGIN" (fourth (t-find-method 0 (mxr :3d set-window-origin)))
           (mxw :3d set-window-origin (mode upper-left) (flip-y true)))
  (t-check "init SET_VIEWPORT_Z_CLIP" (fourth (t-find-method 0 (mxr :3d set-viewport-z-clip))) 0)

  ;; Secondary recording: Barrier + Texture/Sampler pools
  (setq *t-calls* nil)
  (nvn-texture-pool-initialize tp mp #x4000 128)
  (nvn-sampler-pool-initialize sp mp #x6000 64)
  (nvn-cmd-begin-recording cb)
  (nvn-cmd-barrier cb (logior +nvn-barrier-order-primitives+ +nvn-barrier-inv-shader+ +nvn-barrier-inv-texture+))
  (nvn-cmd-set-texture-pool cb tp)
  (nvn-cmd-set-sampler-pool cb sp)
  (let ((h-sub (nvn-cmd-end-recording cb)))
    ;; Primary recording: CallCommands(h-sub), mid-recording AddCommandMemory, then another Barrier
    (nw64 handles h-sub)
    (nvn-cmd-begin-recording cb)
    (nvn-cmd-call-commands cb 1 handles)
    (nvn-cmd-add-command-memory cb mp #x10000 #x8000)
    (nvn-cmd-barrier cb +nvn-barrier-inv-zcull+)
    (let ((h-main (nvn-cmd-end-recording cb)))
      (t-check "cmd mem size" (nvn-cmd-get-command-memory-size cb) #x8000)
      (t-check "cmd mem used > 0" (> (nvn-cmd-get-command-memory-used cb) 0) t)
      (nw64 handles h-main)
      (nvn-queue-submit-commands q 1 handles)
      (nvn-queue-flush q)
      (t-check "WAIT_FOR_IDLE emitted" (not (null (t-find-method 0 (mxr :3d wait-for-idle)))) t)
      (t-check "INVALIDATE_SHADER_CACHES_NO_WFI"
               (fourth (t-find-method 0 (mxr :3d invalidate-shader-caches-no-wfi))) #x1011)
      (t-check "INVALIDATE_TEXTURE_DATA_CACHE_NO_WFI"
               (not (null (t-find-method 0 (mxr :3d invalidate-texture-data-cache-no-wfi)))) t)
      (t-check "INVALIDATE_ZCULL from 2nd segment"
               (not (null (t-find-method 0 (mxr :3d invalidate-zcull)))) t)
      (t-check "3D tex pool max index" (fourth (t-find-method 0 (mxr :3d set-tex-header-pool-c))) 127)
      (t-check "compute tex pool max index" (fourth (t-find-method 1 (mxr :compute set-tex-header-pool-c))) 127)
      (t-check "3D smp pool max index" (fourth (t-find-method 0 (mxr :3d set-tex-sampler-pool-c))) 63)
      (t-check "compute smp pool max index" (fourth (t-find-method 1 (mxr :compute set-tex-sampler-pool-c))) 63)))

  ;; Inlined SDK command-buffer wrappers write a state byte at +0x10; command memory tracking must stay intact
  (nvn-cmd-add-command-memory cb mp #x18094 #x8000)
  (nw8 (+ cb #x10) 1)
  (nvn-cmd-begin-recording cb)
  (nvn-cmd-barrier cb +nvn-barrier-inv-zcull+)
  (let ((h-one (nvn-cmd-end-recording cb)))
    (t-check "cmd mem size after +0x10 write" (nvn-cmd-get-command-memory-size cb) #x8000)
    (t-check "cmd mem used after +0x10 write" (nvn-cmd-get-command-memory-used cb) 4)
    ;; >1024 GPFIFO entries must flush in chunks rather than dropping excess entries
    (let ((many-handles (+ +t-obj-base+ #x2000))
          (n-many 1100))
      (dotimes (i n-many) (nw64 (+ many-handles (* 8 i)) h-one))
      (setq *t-calls* nil)
      (nvn-queue-submit-commands q n-many many-handles)
      (nvn-queue-flush q)
      (t-check "chunked GPFIFO ran all 1100 segments"
               (count (mxr :3d invalidate-zcull) *t-calls* :key #'third)
               n-many))
    ;; SubmitCommands drains Maxwell synchronously so guest command memory can be recycled immediately
    (setq *t-calls* nil)
    (nw64 handles h-one)
    (nvn-queue-submit-commands q 1 handles)
    (t-check "SubmitCommands drained without separate Flush"
             (count (mxr :3d invalidate-zcull) *t-calls* :key #'third)
             1)
    ;; DeviceSetWindowOriginMode / DeviceSetDepthMode called after QueueInitialize sync on next SubmitCommands
    (nvn-device-set-window-origin-mode dev +nvn-origin-upper-left+)
    (nvn-device-set-depth-mode dev +nvn-depth-zero+)
    (setq *t-calls* nil)
    (nvn-queue-submit-commands q 1 handles)
    (let ((wo (find (mxr :3d set-window-origin) *t-calls* :key #'third))
          (zc (find (mxr :3d set-viewport-z-clip) *t-calls* :key #'third)))
      (t-check "post-init DeviceSetWindowOriginMode synced on submit"
               (and wo (= (fourth wo) (mxw :3d set-window-origin (mode upper-left) (flip-y false)))) t)
      (t-check "post-init DeviceSetDepthMode synced on submit"
               (and zc (= (fourth zc) (mxv :3d set-viewport-z-clip range zero-to-positive-w))) t))
    ;; Switching back to LOWER_LEFT sets FLIP_Y=true with MODE=UPPER_LEFT
    (nvn-device-set-window-origin-mode dev +nvn-origin-lower-left+)
    (setq *t-calls* nil)
    (nvn-queue-submit-commands q 1 handles)
    (let ((wo (find (mxr :3d set-window-origin) *t-calls* :key #'third)))
      (t-check "post-init LOWER_LEFT sets mode=upper-left flip-y=true"
               (and wo (= (fourth wo) (mxw :3d set-window-origin (mode upper-left) (flip-y true)))) t))
    ;; Subsequent submit with unchanged device modes emits no redundant mode methods
    (setq *t-calls* nil)
    (nvn-queue-submit-commands q 1 handles)
    (t-check "unchanged device modes emit no redundant methods"
             (list (count (mxr :3d set-window-origin) *t-calls* :key #'third)
                   (count (mxr :3d set-viewport-z-clip) *t-calls* :key #'third))
             '(0 0))
    ;; Queue memory usage counters track submitted command/control bytes and reset cleanly
    (let ((cmd-u (nvn-q-stat-get q 0))
          (ctl-u (nvn-q-stat-get q 1)))
      (nvn-q-stat-reset q)
      (t-check "queue memory usage counters track and reset"
               (list (> cmd-u 0) (> ctl-u 0) (nvn-q-stat-get q 0) (nvn-q-stat-get q 1))
               '(t t 0 0))))

  ;; ClearDepthStencil: partial stencil-mask uses MME passthrough/replay + respect-stencil-mask;
  ;; full (#xFF) and low-8-zero (#x100) masks take the fast path without MME passthrough
  (let ((h-part 0) (h-full 0) (h-zero 0))
    (nvn-cmd-begin-recording cb)
    (nvn-cmd-clear-depth-stencil cb #x3F800000 1 #x5A #x0F)
    (setq h-part (nvn-cmd-end-recording cb))
    (nvn-cmd-begin-recording cb)
    (nvn-cmd-clear-depth-stencil cb #x3F800000 1 #x5A #xFF)
    (setq h-full (nvn-cmd-end-recording cb))
    (nvn-cmd-begin-recording cb)
    (nvn-cmd-clear-depth-stencil cb #x3F800000 0 #x5A #x100)
    (setq h-zero (nvn-cmd-end-recording cb))
    ;; Partial mask (#x0F)
    (nw64 handles h-part)
    (setq *t-calls* nil)
    (nvn-queue-submit-commands q 1 handles)
    (let* ((mme-modes (mapcar #'fourth (remove-if-not (lambda (c) (= (third c) (mxr :3d set-mme-shadow-ram-control))) *t-calls*)))
           (smasks (mapcar #'fourth (remove-if-not (lambda (c) (= (third c) (mxr :3d set-stencil-mask))) *t-calls*)))
           (ctls (mapcar #'fourth (remove-if-not (lambda (c) (= (third c) (mxr :3d set-clear-surface-control))) *t-calls*)))
           (cs (find (mxr :3d clear-surface) *t-calls* :key #'third)))
      (t-check "partial stencil clear emits MME passthrough/replay/track"
               mme-modes
               (list (mxv :3d set-mme-shadow-ram-control mode method-passthrough)
                     (mxv :3d set-mme-shadow-ram-control mode method-replay)
                     (mxv :3d set-mme-shadow-ram-control mode method-track)))
      (t-check "partial stencil clear sets stencil-mask #x0F then replays" smasks '(#x0F 0))
      (t-check "partial stencil clear enables respect-stencil-mask then replays"
               ctls
               (list (mxw :3d set-clear-surface-control (use-scissor0 true) (respect-stencil-mask true)) 0))
      (t-check "partial stencil clear sets depth+stencil clear bits" (and cs (fourth cs)) 3))
    ;; Full mask (#xFF) takes fast path (no MME passthrough, respect-stencil-mask false)
    (nw64 handles h-full)
    (setq *t-calls* nil)
    (nvn-queue-submit-commands q 1 handles)
    (t-check "full stencil clear emits no MME shadow control"
             (count (mxr :3d set-mme-shadow-ram-control) *t-calls* :key #'third) 0)
    (let ((ctl (find (mxr :3d set-clear-surface-control) *t-calls* :key #'third)))
      (t-check "full stencil clear leaves respect-stencil-mask false"
               (and ctl (= (fourth ctl) (mxw :3d set-clear-surface-control (use-scissor0 true)))) t))
    ;; Low-8-zero mask (#x100) does not set stencil clear bit
    (nw64 handles h-zero)
    (setq *t-calls* nil)
    (nvn-queue-submit-commands q 1 handles)
    (let ((cs (find (mxr :3d clear-surface) *t-calls* :key #'third)))
      (t-check "low-8-zero stencil mask clears neither depth nor stencil" (and cs (fourth cs)) 0)))

  ;; Null cb/pool guards on cmdbuf lifecycle and barrier helpers emit nothing
  (let ((w0 *nvn-words-written*))
    (nvn-cmd-add-command-memory 0 mp 0 #x1000)
    (nvn-cmd-add-command-memory cb 0 0 #x1000)
    (nvn-cmd-add-control-memory 0 #x1000 #x1000)
    (nvn-cmd-call-commands 0 1 handles)
    (nvn-cmd-barrier 0 (logior +nvn-barrier-inv-shader+ +nvn-barrier-inv-zcull+))
    (t-check "cmdbuf null guards emit nothing" (- *nvn-words-written* w0) 0))

  (nvn-cmd-finalize cb)
  (nvn-queue-finalize q)
  (nvn-device-finalize dev))
