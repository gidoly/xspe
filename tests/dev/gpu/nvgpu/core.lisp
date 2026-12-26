;; Standalone unit test for src/dev/gpu/nvgpu (both GM20B and GA10F models, no isa.sm53).
(in-package :dev.gpu.nvgpu)

(defun check (what got want)
  (format t "~A ~A: ~S~@[ (want ~S)~]~%" (if (equal got want) "ok" "FAIL") what got (unless (equal got want) want)))

;; 1. Model metadata & GMMU address space parameters
(check "model"
       (list (nvgpu-model)
             (mx-model-case (:ga10f :ga10f) (:gm20b :gm20b))
             (nvgpu-model-has :pcas2)
             (nvgpu-model-value :gpfifo-class)
             +gmmu-pool+
             +gmmu-views+)
       (nvgpu-model-case
         (:ga10f '(ga10f :ga10f t #xC76F #x300000000 2))
         (t '(gm20b :gm20b nil #xB06F #x100000000 6))))

;; 2. GPFIFO / pushbuffer header packing
(let ((h (pb-header +pb-increasing+ 2 #x123 4))
      (gf (logior #x10000000 (ash 64 42) (ash 1 63))))
  (check "pb/gpfifo"
         (list (pb-header-mode h) (pb-header-subchannel h) (pb-header-method h) (pb-header-count h)
               (gpfifo-addr gf) (gpfifo-size gf) (gpfifo-sync gf))
         '(1 2 #x123 4 #x10000000 64 1)))

;; 3. Syncpoint allocation, increment, promise, and GVA lookup
(mx-syncpt-reset)
(let ((sp (maxwell-channel-open)))
  (maxwell-syncpt-promise sp 3)
  (maxwell-syncpt-incr sp)
  (maxwell-syncpt-set-gva sp #x20000)
  (check "syncpt"
         (list sp (maxwell-syncpt-read sp) (maxwell-syncpt-max sp)
               (maxwell-syncpt-reached-p sp 1) (maxwell-syncpt-reached-p sp 2)
               (mx-syncpt-shim-find #x20010))
         (list +syncpt-first+ 1 3 t nil +syncpt-first+))
  (maxwell-syncpt-free sp))

;; 4. Block-linear GOB offsets (GM20B vs GA10F T239 bits 5/6 swap) and surface size
(check "gob"
       (list (mx-bl-offset 16 1 0 64 8 0 0)
             (mx-bl-offset 0 2 0 64 8 0 0)
             (mx-bl-size 64 8 1 0 0))
       (nvgpu-model-case
         (:ga10f '(80 32 512))
         (t '(48 64 512))))

;; 5. Silent sanity checks for VA bounds, pool bounds, stage unit range, and BL band-step
(unless (and (= (mx-valid-va-p #x1000) 1)
             (= (mx-valid-va-p +gmmu-va-limit+) 0)
             (mx-pool-ok-p #x6000 0)
             (not (mx-pool-ok-p +gmmu-va-limit+ 0))
             (> (mx-band-step #x1000000 nil t 0 0 4096 4096 16384 4096 0 1 0 4) 0)
             (= (+mx-corner-ok+) 7))
  (error "FAIL nvgpu helper sanity check"))

;; 6. Silent regression checks for 3D dirty tracking (GM20B/GA10F) and DRAW_TEXTURE channel invalidation
(unless (and (= (mx-3d-method-dirty-bits (mxr :3d set-index-buffer-a)) 0)
             (= (mx-3d-method-dirty-bits (mxr :3d set-index-buffer-b)) 0)
             (= (mx-3d-method-dirty-bits
                 (mx-model-case (:ga10f (mxr :3d set-index-buffer-size-a))
                                (t (mxr :3d set-index-buffer-c))))
                0)
             (= (mx-3d-method-dirty-bits
                 (mx-model-case (:ga10f (mxr :3d set-index-buffer-size-b))
                                (t (mxr :3d set-index-buffer-d))))
                0)
             (= (mx-3d-method-dirty-bits (mxr :3d bind-group-constant-buffer 0)) #x40)
             (= (mx-3d-method-dirty-bits (mxr :3d bind-group-constant-buffer 4)) #x40)
             (= (mx-3d-method-dirty-bits (mxr :3d set-ct-select)) #x01)
             (= (mx-3d-method-dirty-bits (mxr :3d set-viewport-scale-x 0)) #x02)
             (= (mx-3d-method-dirty-bits (mxr :3d ogl-set-cull-face)) #x04)
             (= (mx-3d-method-dirty-bits (mxr :3d set-window-origin)) #x06)
             (= (mx-3d-method-dirty-bits (mxr :3d set-depth-test)) #x08)
             (= (mx-3d-method-dirty-bits (mxr :3d set-blend 0)) #x10)
             (= (mx-3d-method-dirty-bits (mxr :3d set-blend 1)) #x10)
             (= (mx-3d-method-dirty-bits (mxr :3d set-blend 7)) #x10)
             (= (mx-3d-method-dirty-bits (mxr :3d set-stream-output)) #x20)
             (= (mx-3d-method-dirty-bits 1) #xFF)
             (= (mx-3d-method-dirty-bits 4096) #xFF))
  (error "FAIL nvgpu mx-3d-method-dirty-bits check"))

(maxwell-reset)
(mx-3d-reset 0)
(mx-3d-reset 1)
(mx-3d-method 0 (mxr :3d set-alpha-func) (mxv :3d set-alpha-func v ogl-always) 1)
(mx-3d-method 0 (mxr :3d set-depth-test) 1 1)
(mx-3d-method 1 (mxr :3d set-alpha-func) (mxv :3d set-alpha-func v ogl-always) 1)
(mx-3d-method 1 (mxr :3d set-depth-test) 0 1)
(mx-3d-derive-dirty 0 (gfx-code topology triangle-list))
(unless (and (= (aref *mx-3d-dirty* 0) 0)
             (= *mx-3d-last-ch* 0)
             (= (gfx-ref *mx-gfx* depth test) 1))
  (error "FAIL nvgpu initial derive-dirty check"))
;; Input-only method leaves dirty bits clear; CB bind marks #x40
(mx-3d-method 0 (mxr :3d set-index-buffer-a) 0 1)
(unless (= (aref *mx-3d-dirty* 0) 0)
  (error "FAIL nvgpu input-only method dirtied state"))
(mx-3d-method 0 (mxr :3d bind-group-constant-buffer 4) 0 1)
(unless (= (aref *mx-3d-dirty* 0) #x40)
  (error "FAIL nvgpu cb bind dirty bit check"))
(mx-3d-derive-dirty 0 (gfx-code topology triangle-list))
(unless (and (= (aref *mx-3d-dirty* 0) 0)
             (= *mx-3d-last-ch* 0))
  (error "FAIL nvgpu re-derive cleared dirty check"))
;; DRAW_TEXTURE on channel 1 must invalidate *mx-3d-last-ch* so channel 0 re-derives *mx-gfx*
(mx-3d-method 1 (mxr :3d draw-texture-src-y0) 0 1)
(unless (= *mx-3d-last-ch* #xFFFFFFFF)
  (error "FAIL nvgpu draw-texture did not invalidate *mx-3d-last-ch*"))
(setf (gfx-ref *mx-gfx* depth test) 0)
(mx-3d-derive-dirty 0 (gfx-code topology triangle-list))
(unless (and (= *mx-3d-last-ch* 0)
             (= (gfx-ref *mx-gfx* depth test) 1))
  (error "FAIL nvgpu channel 0 did not re-derive after draw-texture"))
(mx-draw-reset)
(unless (and (= *mx-3d-last-ch* #xFFFFFFFF)
             (= (aref *mx-3d-dirty* 0) #xFF)
             (= *mx-3d-dyn-dirty* 63))
  (error "FAIL nvgpu mx-draw-reset did not reset dirty state"))
;; *mx-3d-dyn-dirty* accumulation per dirty group
(mx-3d-derive-dirty 0 (gfx-code topology triangle-list))
(setq *mx-3d-dyn-dirty* 0)
(mx-3d-method 0 (mxr :3d set-viewport-scale-x 0) 1 1)
(mx-3d-derive-dirty 0 (gfx-code topology triangle-list))
(unless (= (logand *mx-3d-dyn-dirty* 3) 3)
  (error "FAIL nvgpu viewport write did not set vp|sc dyn-dirty bits (got ~X)" *mx-3d-dyn-dirty*))
(setq *mx-3d-dyn-dirty* 0)
(mx-3d-method 0 (mxr :3d set-blend 1) 1 1)
(mx-3d-derive-dirty 0 (gfx-code topology triangle-list))
(unless (/= (logand *mx-3d-dyn-dirty* 32) 0)
  (error "FAIL nvgpu blend[1] write did not set blend dyn-dirty bit (got ~X)" *mx-3d-dyn-dirty*))
