;;;; package.lisp - the OS.HORIZON.SERVICE package: Horizon's services, the bodies of their IPC commands.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Each service is a file of DEFIPC-COMMAND forms (src/os/horizon/ipc/iface.lisp),
;;;; each command declared with its body (src/os/horizon/service/README.md). The IPC area serves
;;;; the requests and makes the dispatch from these bodies.

(defpackage :os.horizon.service
  (:use :cl :core :lib :isa.a64 :dev.gpu.nvgpu :os.horizon :sched :os.horizon.kernel :os.horizon.ipc
        :os.horizon.fs :lib.opus :lib.mii)
  (:export
    ;; the results (sm.lisp, set.lisp)
    #:rc-sm-invalid-name #:rc-sm-not-registered #:rc-sm-not-allowed #:rc-set-language-out-of-range
    ;; the system's settings (set.lisp)
    #:*set-language*
    ;; nvdrv syncpoint allocator & unlocked GPU execution gate (nvdrv.lisp)
    #:nv-syncpt-alloc #:nv-syncpt-free #:nv-gpu-wait-idle #:nv-gpu-run-unlocked
    #:nv-gpu-stage-begin #:nv-gpu-stage-entry #:nv-gpu-stage-room-p
    #:nv-gpu-kick #:nv-gpu-staged-count #:nv-syncpt-wake-hook
    ;; nvmap direct handle lifecycle for NVN surfaces (nvmem.lisp)
    #:nvmap-handle-new #:nvmap-handle-drop
    ;; a frame the GPU drew, shown (vi.lisp)
    #:vi-show-gpu #:vi-show-gpu-cpu
    ;; Switch 2 gsv native image lookup for NVN native-handle memory pools (gsv.lisp)
    #:gsv-native-image-cpu #:gsv-native-image-size
    ;; audio renderer backend for native nn::audio hooks (audio.lisp)
    #:audren-revision #:audren-work-size #:audren-open #:audren-close #:audren-update #:audren-wake-if-threaded
    #:audren-wait-dsp #:*ar-dsp-busy*
    #:audren-started #:audren-stopped #:*ar-made* #:*ar-open* #:*ar-state* #:*ar-manual*
    #:*ar-rate* #:*ar-samples* #:*ar-mix-buffers* #:*ar-limit* #:*ar-drop* #:*ar-ev*
    #:rc-audio-invalid-revision #:rc-audio-operation-failed #:rc-audio-invalid-update-info
    #:rc-audio-not-supported #:rc-audio-invalid-handle
    ;; hardware Opus decoder backend for native nn::codec hooks (audio.lisp)
    #:hwopus-max-decoders #:hwopus-open #:hwopus-free #:hwopus-decode-slot
    #:hwopus-slot-channels #:hwopus-packet-samples-slot
    #:opus-work-size #:*opus-size* #:*hwopus-consumed* #:*hwopus-samples*))
