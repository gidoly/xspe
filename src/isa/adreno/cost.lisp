;;;; cost.lisp - Adreno's declarative render-pass and barrier cost model (src/core/passplan.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Tile-based deferred renderer (TBDR) with on-chip GMEM tile memory (ubwc.lisp):
;;;;   - Moving a tile between sysmem RAM and GMEM (:load-ram / :store-ram) is very expensive, while
;;;;     in-tile fast clear (:load-clear) and on-chip GMEM tile reads (:tile-read, framebuffer fetch /
;;;;     programmable blend) stay on chip for near-zero bandwidth.
;;;;   - The 2D blitter engine (:2d, present.lisp) handles copies, fills, resolves and scanout blits
;;;;     cheaper than compute or 3D, sequentially on the command processor ring.
;;;;   - Surgical PM4 CP_EVENT_WRITE cache syncs (CCU color/depth flush, UCHE texture/vertex/shader
;;;;     invalidate, 2D CCU sync) avoid the heavy CP_WAIT_FOR_IDLE full pipeline drain.

(in-package :isa.adreno)

(define-pass-host :adreno
  :architecture :tbdr
  :engines ((:cpu      :memory :host :pass-capable nil
                       :ops (:draw :clear :clear-masked :dispatch :copy :fill :resolve :write-back :flip :shade-vp :shade-fp)
                       :base-cost 20 :launch-cost 0 :per-item-cost 32
                       :op-item-cost ((:clear . 1) (:copy . 1) (:fill . 1) (:write-back . 1) (:shade-vp . 24) (:shade-fp . 32))
                       :switch-cost 0 :async-with (:graphics :compute :2d))
            (:graphics :memory :host :pass-capable t
                       :ops (:draw :draw-indirect :clear :clear-masked :resolve :flip :shade-vp :shade-fp)
                       :base-cost 5 :launch-cost 16000 :per-item-cost 2
                       :op-item-cost ((:clear . 0) (:shade-vp . 2) (:shade-fp . 2))
                       :switch-cost 20 :async-with (:cpu))
            (:compute  :memory :host :pass-capable nil
                       :ops (:dispatch :dispatch-indirect :copy :fill :write-back :shade-vp :shade-fp)
                       :base-cost 5 :op-cost ((:copy . 10) (:fill . 8))
                       :launch-cost 15000 :per-item-cost 2 :op-item-cost ((:copy . 0) (:fill . 0) (:shade-vp . 2) (:shade-fp . 2))
                       :switch-cost 24 :async-with (:cpu))
            (:2d       :memory :host :pass-capable nil
                       :ops (:copy :fill :clear :resolve :write-back :flip)
                       :base-cost 3 :launch-cost 10000 :per-item-cost 0
                       :switch-cost 14 :async-with (:cpu)))
  :pass-cost (:begin 90 :end 90 :load-ram 240 :store-ram 240 :load-clear 6
              :tile-read 4 :pixel-interlock nil)
  :barriers ((:adreno-uche-inv-vtx     :cost 10  :domains (:vertex))
             (:adreno-uche-inv-tex     :cost 12  :domains (:texture))
             (:adreno-uche-flush-shdr  :cost 16  :domains (:shader))
             (:adreno-ccu-inv-2d       :cost 16  :domains (:copy))
             (:adreno-ccu-flush-color  :cost 22  :domains (:color))
             (:adreno-ccu-flush-depth  :cost 22  :domains (:depth))
             (:adreno-host-sync        :cost 34  :domains (:host))
             (:adreno-wait-for-idle    :cost 180 :domains (:all))))

;;;; Hardware-calibrated Adreno GPU cost models captured directly on real Android
;;;; silicon via Amberlith's universal soccost suite (scarletnx/amberlith#272).
;;;; Registering these preserves the build's *COST-GPU* so desktop GPU builds keep
;;;; their own host GPU model while Adreno planners and tests query ADRENO-A610 /
;;;; ADRENO-A830 directly via CORE:FIND-COST-MODEL.

(eval-when (:compile-toplevel :load-toplevel :execute)

  (defvar *adreno-cost-models* nil
    "registered hardware-calibrated Adreno GPU cost model symbols")

  (defun register-adreno-cost (name unit doc props rows)
    "Register an Adreno GPU cost model in core without clobbering *COST-GPU*."
    (let ((gpu *cost-gpu*))
      (core::register-cost-model name :adreno :gpu unit doc props rows)
      (setq *cost-gpu* gpu)
      (pushnew name *adreno-cost-models*)
      name))

  (register-adreno-cost
   'adreno-a610 :ns
   "Qualcomm Adreno 610 (SM6115 a6xx gen 1 low tier, KGSL + Vulkan + NNAPI Amberlith real-silicon calibrated)"
   '(:soc "SM6115" :platform "bengal" :gpu-id 610 :chip 6 :isa-gen 600
     :gmem-bytes 135168 :num-ccu 1 :scanout-ubwc t
     :kgsl-submit-ns 12240 :kgsl-submit-p99-ns 217187
     :kgsl-wait-ns 12813 :kgsl-wait-p99-ns 647135
     :vk-submit-wait-ns 74525 :vk-submit-wait-p99-ns 225176
     :vk-compute-dispatch-ns 158958 :vk-compute-dispatch-p99-ns 264531
     :vk-upload-64k-mbps 67 :vk-upload-1m-mbps 732
     :vk-readback-64k-mbps 24 :vk-readback-1m-mbps 47
     :vk-copy-1m-mbps 2884 :vk-fill-1m-mbps 1098
     :nnapi-device-count 4 :nnapi-accel-count 2
     :nnapi-add-ns 5115104 :nnapi-gemm-ns 19449844
     :refresh-hz 60 :audio-sample-rate-hz 48000 :audio-frames-per-burst 1922
     :rates (((:submit :handle) 12240000000) ((:gpu :wait) 12813000000)
             ((:gpu :submit) 74525000000) ((:gpu :compute-dispatch) 158958000000)
             ((:cpu :upload :gpu) 1366635) ((:gpu :readback :cpu) 21175742)
             ((:gpu :copy :vram) 346731) ((:gpu :fill :vram) 910759)))
   '((:kgsl-submit (:x 12240  12240  1 "KGSL" :amberlith))
     (:kgsl-wait   (:x 12813  12813  1 "KGSL" :amberlith))
     (:vk-submit   (:x 74525  74525  1 "VK"   :amberlith))
     (:vk-dispatch (:x 158958 158958 1 "VK"   :amberlith))))

  (register-adreno-cost
   'adreno-a830 :ns
   "Qualcomm Adreno 830 (SM8750 a8xx gen 1, KGSL + Vulkan Amberlith real-silicon calibrated)"
   '(:soc "SM8750" :platform "sun" :gpu-id 830 :chip 8 :isa-gen 800
     :num-ccu 6 :num-slices 3 :scanout-ubwc t
     :kgsl-submit-ns 573 :kgsl-submit-p99-ns 8907
     :kgsl-wait-ns 108594 :kgsl-wait-p99-ns 166042
     :vk-submit-wait-ns 114375 :vk-submit-wait-p99-ns 124909
     :vk-compute-dispatch-ns 106094 :vk-compute-dispatch-p99-ns 151562
     :vk-upload-64k-mbps 552 :vk-upload-1m-mbps 2210
     :vk-readback-64k-mbps 351 :vk-readback-1m-mbps 772
     :vk-copy-1m-mbps 17482 :vk-fill-1m-mbps 19417
     :nnapi-device-count 1
     :refresh-hz 60 :audio-sample-rate-hz 48000 :audio-frames-per-burst 3844
     :rates (((:submit :handle) 573000000) ((:gpu :wait) 108594000000)
             ((:gpu :submit) 114375000000) ((:gpu :compute-dispatch) 106094000000)
             ((:cpu :upload :gpu) 452489) ((:gpu :readback :cpu) 1295337)
             ((:gpu :copy :vram) 57202) ((:gpu :fill :vram) 51501)))
   '((:kgsl-submit (:x 573    573    1 "KGSL" :amberlith))
     (:kgsl-wait   (:x 108594 108594 1 "KGSL" :amberlith))
     (:vk-submit   (:x 114375 114375 1 "VK"   :amberlith))
     (:vk-dispatch (:x 106094 106094 1 "VK"   :amberlith)))))
