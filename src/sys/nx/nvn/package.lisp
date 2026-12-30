;;;; package.lisp - the SYS.NX.NVN package: the NVN hooks' layer in hle, writing Maxwell methods.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;;
;;;; In hle mode on the Switch (src/sys/nx/machine.cmake, XSPE_MACHINE_HLE_AREAS),
;;;; a game's NVN calls are translated directly into Maxwell pushbuffer words
;;;; (3D, Compute, I2M, 2D, DMA and puller methods) and submitted through
;;;; src/dev/gpu/nvgpu's puller and channels, so xspe's NVIDIA GPU engine descriptions
;;;; perform all state derivation, draws, clears, copies, blits and sync.

(defpackage :sys.nx.nvn
  (:use :cl :core :lib :isa.a64 :dev.gpu.nvgpu :os.horizon.service :os.horizon.nn)
  (:export
    ;; reset and counters (defs.lisp, emit.lisp, window.lisp)
    #:nvn-reset #:nvn-set-unpaced #:*nvn-refused* #:*nvn-words-written* #:*nvn-submits*
    ;; subchannels (defs.lisp)
    #:+nvn-sub-3d+ #:+nvn-sub-compute+ #:+nvn-sub-i2m+ #:+nvn-sub-2d+ #:+nvn-sub-dma+
    ;; device (device.lisp)
    #:nvn-device-builder-set-defaults #:nvn-device-builder-set-flags #:nvn-device-builder-get-flags
    #:nvn-device-initialize #:nvn-device-finalize
    #:nvn-device-set-window-origin-mode #:nvn-device-get-window-origin-mode
    #:nvn-device-set-depth-mode #:nvn-device-get-depth-mode
    #:nvn-device-get-integer
    #:nvn-device-get-texture-handle #:nvn-device-get-separate-texture-handle
    #:nvn-device-get-separate-sampler-handle #:nvn-device-get-image-handle
    #:nvn-device-get-current-timestamp-in-nanoseconds
    ;; memory pools, buffers, textures, descriptor pools (mem.lisp)
    #:nvn-memory-pool-builder-set-defaults #:nvn-memory-pool-builder-set-device
    #:nvn-memory-pool-builder-set-storage #:nvn-memory-pool-builder-set-flags
    #:nvn-memory-pool-initialize #:nvn-memory-pool-finalize
    #:nvn-memory-pool-get-buffer-address #:nvn-memory-pool-get-size
    #:nvn-memory-pool-get-flags #:nvn-memory-pool-map
    #:nvn-buffer-builder-set-defaults #:nvn-buffer-builder-set-device #:nvn-buffer-builder-set-storage
    #:nvn-buffer-initialize #:nvn-buffer-finalize #:nvn-buffer-get-address #:nvn-buffer-get-size #:nvn-buffer-map
    #:nvn-texture-builder-set-defaults #:nvn-texture-builder-set-device #:nvn-texture-builder-set-flags
    #:nvn-texture-builder-set-target #:nvn-texture-builder-set-width #:nvn-texture-builder-set-height
    #:nvn-texture-builder-set-depth #:nvn-texture-builder-set-size-2d #:nvn-texture-builder-set-size-3d
    #:nvn-texture-builder-set-levels #:nvn-texture-builder-set-format #:nvn-texture-builder-set-samples
    #:nvn-texture-builder-set-stride #:nvn-texture-builder-set-storage
    #:nvn-texture-builder-get-storage-size #:nvn-texture-builder-get-storage-alignment
    #:nvn-texture-initialize #:nvn-texture-finalize #:nvn-texture-get-width #:nvn-texture-get-height
    #:nvn-texture-get-depth #:nvn-texture-get-format #:nvn-texture-get-target
    #:nvn-texture-get-storage-size #:nvn-texture-get-texture-address
    #:nvn-texture-pool-initialize #:nvn-texture-pool-finalize
    #:nvn-sampler-pool-initialize #:nvn-sampler-pool-finalize
    ;; queue (queue.lisp)
    #:nvn-queue-builder-set-defaults #:nvn-queue-builder-set-device #:nvn-queue-builder-set-flags
    #:nvn-queue-builder-set-command-memory-size #:nvn-queue-builder-set-compute-memory-size
    #:nvn-queue-builder-set-control-memory-size #:nvn-queue-builder-set-command-flush-threshold
    #:nvn-queue-builder-get-queue-memory-size #:nvn-queue-builder-set-queue-memory
    #:nvn-queue-initialize #:nvn-queue-finalize #:nvn-queue-channel
    #:nvn-queue-submit-commands #:nvn-queue-flush #:nvn-queue-finish
    ;; command buffer (cmdbuf.lisp)
    #:nvn-cmd-initialize #:nvn-cmd-finalize
    #:nvn-cmd-add-command-memory #:nvn-cmd-add-control-memory
    #:nvn-cmd-get-command-memory-size #:nvn-cmd-get-command-memory-used #:nvn-cmd-get-command-memory-free
    #:nvn-cmd-get-control-memory-size #:nvn-cmd-get-control-memory-used #:nvn-cmd-get-control-memory-free
    #:nvn-cmd-begin-recording #:nvn-cmd-end-recording #:nvn-cmd-call-commands
    #:nvn-cmd-barrier #:nvn-cmd-set-texture-pool #:nvn-cmd-set-sampler-pool
    ;; state objects and binds (state.lisp)
    #:nvn-blend-state-set-defaults #:nvn-blend-state-set-blend-target
    #:nvn-blend-state-set-blend-func #:nvn-blend-state-set-blend-equation
    #:nvn-color-state-set-defaults #:nvn-color-state-set-blend-enable
    #:nvn-color-state-set-logic-op #:nvn-color-state-set-alpha-test
    #:nvn-channel-mask-state-set-defaults #:nvn-channel-mask-state-set-channel-mask
    #:nvn-depth-stencil-state-set-defaults #:nvn-depth-stencil-state-set-depth-test-enable
    #:nvn-depth-stencil-state-set-depth-write-enable #:nvn-depth-stencil-state-set-depth-func
    #:nvn-depth-stencil-state-set-stencil-test-enable #:nvn-depth-stencil-state-set-stencil-func
    #:nvn-depth-stencil-state-set-stencil-op
    #:nvn-polygon-state-set-defaults #:nvn-polygon-state-set-cull-face
    #:nvn-polygon-state-set-front-face #:nvn-polygon-state-set-polygon-mode
    #:nvn-polygon-state-set-polygon-offset-enables
    #:nvn-multisample-state-set-defaults #:nvn-multisample-state-set-multisample-enable
    #:nvn-multisample-state-set-samples #:nvn-multisample-state-set-alpha-to-coverage-enable
    #:nvn-vertex-attrib-state-set-defaults #:nvn-vertex-attrib-state-set-format
    #:nvn-vertex-attrib-state-set-stream-index
    #:nvn-vertex-stream-state-set-defaults #:nvn-vertex-stream-state-set-stride
    #:nvn-vertex-stream-state-set-divisor
    #:nvn-cmd-bind-blend-state #:nvn-cmd-bind-color-state #:nvn-cmd-bind-channel-mask-state
    #:nvn-cmd-bind-depth-stencil-state #:nvn-cmd-bind-polygon-state #:nvn-cmd-bind-multisample-state
    #:nvn-cmd-bind-vertex-attrib-state #:nvn-cmd-bind-vertex-stream-state
    #:nvn-cmd-bind-vertex-buffer #:nvn-cmd-bind-uniform-buffer
    #:nvn-cmd-set-viewport #:nvn-cmd-set-depth-range #:nvn-cmd-set-scissor
    #:nvn-cmd-set-blend-color #:nvn-cmd-set-stencil-value-mask #:nvn-cmd-set-stencil-mask
    #:nvn-cmd-set-stencil-ref #:nvn-cmd-set-line-width #:nvn-cmd-set-point-size
    #:nvn-cmd-set-alpha-ref #:nvn-cmd-set-polygon-offset-clamp #:nvn-cmd-set-primitive-restart
    #:nvn-cmd-set-rasterizer-discard #:nvn-cmd-set-render-targets
    ;; programs (prog.lisp)
    #:nvn-program-initialize #:nvn-program-finalize #:nvn-program-set-shaders #:nvn-cmd-bind-program
    ;; draws, clears and compute dispatch (draw.lisp, cmdwork.lisp)
    #:nvn-cmd-draw-arrays #:nvn-cmd-draw-arrays-instanced
    #:nvn-cmd-draw-elements #:nvn-cmd-draw-elements-base-vertex #:nvn-cmd-draw-elements-instanced
    #:nvn-cmd-clear-color #:nvn-cmd-clear-depth-stencil #:nvn-cmd-clear-texture
    #:nvn-cmd-dispatch-compute #:nvn-cmd-dispatch-compute-indirect
    ;; copies and updates (copy.lisp)
    #:nvn-cmd-copy-buffer-to-buffer #:nvn-cmd-copy-buffer-to-texture
    #:nvn-cmd-copy-texture-to-buffer #:nvn-cmd-copy-texture-to-texture
    #:nvn-cmd-update-uniform-buffer
    ;; sync and events (sync.lisp)
    #:nvn-sync-initialize #:nvn-sync-initialize-from-fenced-glsync #:nvn-sync-create-glsync
    #:nvn-sync-finalize #:nvn-sync-wait
    #:nvn-queue-fence-sync #:nvn-queue-wait-sync
    #:nvn-cmd-fence-sync #:nvn-cmd-wait-sync
    #:nvn-event-builder-set-defaults #:nvn-event-builder-set-storage
    #:nvn-event-initialize #:nvn-event-finalize #:nvn-event-get-value #:nvn-event-signal
    #:nvn-cmd-signal-event #:nvn-cmd-wait-event
    ;; loader / proc address resolvers (hooks.lisp; dispatched through os.horizon.nn)
    #:nvn-bootstrap-loader #:nvn-device-get-proc-address))

(in-package :sys.nx.nvn)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defvar *nvn-types* (make-hash-table) "the types of the hooks' typed prototypes (types.lisp)"))

(defmacro defnvn-type (sym &rest plist)
  (when (gethash sym *nvn-types*) (error "~S: defnvn-type twice" sym))
  (setf (gethash sym *nvn-types*) plist)
  nil)
