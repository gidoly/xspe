;;;; bufplan.lisp - the zero-copy solver (src/core/gfx/bufplan.lisp) on the PS2 GS picture's flow of four hosts, and
;;;; the GS's page copies (the engine by size, the counters) after it.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The picture (640 x 448 x 4 bytes = 1146880) from the producer's buffer to the screen and, with frame hashes,
;;;; the CPU's hash. One description of the flow; each host's facts give its plan. Today's passes are the code's
;;;; (docs: the PR that adds this file): amdgpu copies the output slice into a picture array per word, that into
;;;; the window per pixel, and reads the slice again for the hash; sw copies its output to the window per pixel and
;;;; reads it again for the hash; the Adreno writes the CPU's picture into a write-combined buffer per pixel that its
;;;; 2D engine copies to a UBWC scanout buffer; Vulkan blits its device image to the swapchain and copies it to
;;;; cached memory for the hash. No CPU rate is measured yet, so most choices are made by dominance: a plan that
;;;; is no more than another in every term.

(in-package :core)


;; ---- amdgpu: the output slice is in cached host memory (GTT), written by the GPU, a ring of 3 ----------------
(define-buffer-host :amdgpu
  :memories ((:host-cached :where :host :cpu :cached :gpu :remote)
             (:host-wc :where :host :cpu :wc :gpu :remote)
             (:device :where :device :cpu :none :gpu :local)
             (:system :where :host :cpu :cached :gpu :none))
  :rates (((:cpu :read :cached) nil) ((:cpu :write :cached) nil) ((:cpu :swap) nil) ((:cpu :hash) nil)
          ((:call :ffi) nil) ((:window :import) nil))
  :classes (:window-dmabuf :frame-hashes)
  :in-flight 3)
;; the picture shader writes either channel order at the same price
(define-buffer :amdgpu out :memory :host-cached :writer :gpu :ring 3
  :layouts (((:xr24 :linear)) ((:xb24 :linear))))
(define-buffer :amdgpu am-pic :memory :system :writer :cpu :ring 1 :layouts (((:xb24 :linear))))
(define-buffer-flow :amdgpu gs-picture :from out :bytes 1146880
  :consumers ((:screen
               :options ((:dmabuf :via :import :layouts ((:xr24 :linear) (:xb24 :linear))
                                  :terms (((:window :import) :n 1)) :hold 1 :when :window-dmabuf :available nil)
                         (:shm :via :copy :layouts ((:xr24 :linear))
                               :convert (((:xb24 :linear) ((:cpu :swap) :bytes 1)))
                               :terms (((:cpu :read :cached) :bytes 1) ((:cpu :write :cached) :bytes 1)
                                       ((:call :ffi) :n 1))
                               :reads-source t)))
              (:hash :when :frame-hashes
               :options ((:in-place :via :in-place :layouts ((:xr24 :linear) (:xb24 :linear))
                                    :terms (((:cpu :read :cached) :bytes 1) ((:cpu :hash) :bytes 1) ((:call :ffi) :n 1))
                                    :reads-source t))))
  :today ((:out-to-am-pic ((:cpu :read :cached) :bytes 1) ((:call :ffi) :words 1) ((:cpu :write :cached) :bytes 1))
          (:am-pic-to-screen ((:cpu :read :cached) :bytes 1) ((:call :ffi) :words 1) ((:cpu :write :cached) :bytes 1)
                             ((:cpu :swap) :bytes 1))
          (:hash :when :frame-hashes ((:cpu :read :cached) :bytes 1) ((:call :ffi) :words 1) ((:cpu :hash) :bytes 1)))
  :intermediates (am-pic))
;; every class: the screen takes the slice by a copy in its own channel order (no swap), the hash is fused into
;; that read, the picture array is elided; dma-buf is refused (not written yet)
(bufplan-table :amdgpu 'gs-picture)

;; ---- the same, once the dma-buf export is written: which way is cheaper needs rates --------------------------
(define-buffer-host :amdgpu-next
  :memories ((:host-cached :where :host :cpu :cached :gpu :remote) (:system :where :host :cpu :cached :gpu :none))
  :rates (((:cpu :read :cached) nil) ((:cpu :write :cached) nil) ((:cpu :hash) nil) ((:call :ffi) nil)
          ((:window :import) nil))
  :classes (:window-dmabuf)
  :in-flight 3)
(define-buffer :amdgpu-next out :memory :host-cached :writer :gpu :ring 3 :layouts (((:xr24 :linear))))
(define-buffer-flow :amdgpu-next gs-picture :from out :bytes 1146880
  :consumers ((:screen
               :options ((:dmabuf :via :import :layouts ((:xr24 :linear)) :terms (((:window :import) :n 1)) :hold 1
                                  :when :window-dmabuf)
                         (:shm :via :copy :layouts ((:xr24 :linear))
                               :terms (((:cpu :read :cached) :bytes 1) ((:cpu :write :cached) :bytes 1)
                                       ((:call :ffi) :n 1))
                               :reads-source t))))
  :today ((:out-to-screen ((:cpu :read :cached) :bytes 1) ((:call :ffi) :words 1) ((:cpu :write :cached) :bytes 1))))
;; with a dma-buf window, an import against a copy: no rate measured, so the plan names them and keeps today
(bufplan-table :amdgpu-next 'gs-picture)
;; measured (the numbers here are the test's): an import of 40 us against 1146880 bytes read and written at 10 GB/s
;; (100000 fs a byte each: 229 us) and a call of 5 ns: the import wins, and its hold of one frame is checked on the ring of 3
(define-buffer-host :amdgpu-next
  :memories ((:host-cached :where :host :cpu :cached :gpu :remote) (:system :where :host :cpu :cached :gpu :none))
  :rates (((:cpu :read :cached) 100000) ((:cpu :write :cached) 100000) ((:cpu :hash) nil) ((:call :ffi) 5000000)
          ((:window :import) 40000000000))
  :classes (:window-dmabuf)
  :in-flight 3)
(define-buffer :amdgpu-next out :memory :host-cached :writer :gpu :ring 3 :layouts (((:xr24 :linear))))
(define-buffer-flow :amdgpu-next gs-picture :from out :bytes 1146880
  :consumers ((:screen
               :options ((:dmabuf :via :import :layouts ((:xr24 :linear)) :terms (((:window :import) :n 1)) :hold 1
                                  :when :window-dmabuf)
                         (:shm :via :copy :layouts ((:xr24 :linear))
                               :terms (((:cpu :read :cached) :bytes 1) ((:cpu :write :cached) :bytes 1)
                                       ((:call :ffi) :n 1))
                               :reads-source t))))
  :today ((:out-to-screen ((:cpu :read :cached) :bytes 1) ((:call :ffi) :words 1) ((:cpu :write :cached) :bytes 1))))
(bufplan-table :amdgpu-next 'gs-picture)

;; ---- Vulkan: a device-local image; the swapchain's own layout is reached by a blit ---------------------------
;; the GPU copy's rate is navi22's measured vkCmdCopyBuffer, src device-local (1750 fs a byte)
(define-buffer-host :vk
  :memories ((:device :where :device :cpu :none :gpu :local) (:host-cached :where :host :cpu :cached :gpu :remote))
  :rates (((:gpu :copy :device) (:fit "navi22" "vkCmdCopyBuffer" "src device-local"))
          ((:cpu :read :cached) nil) ((:cpu :hash) nil))
  :classes (:swapchain-storage :frame-hashes)
  :in-flight 2)
(define-buffer :vk raster-out :memory :device :writer :gpu :ring 1 :layouts (((:rgba8 :optimal))))
(define-buffer-flow :vk gs-picture :from raster-out :bytes 1146880
  :consumers ((:screen
               :options ((:storage :via :import :layouts ((:rgba8 :optimal)) :when :swapchain-storage :available nil)
                         (:blit :via :copy :convert (((:rgba8 :optimal) ((:gpu :copy :device) :bytes 1))))))
              (:hash :when :frame-hashes
               :options ((:in-place :via :in-place :layouts ((:rgba8 :linear)) :reads-source t)
                         (:readback :via :copy
                                    :convert (((:rgba8 :optimal) ((:gpu :copy :device) :bytes 1)
                                               ((:cpu :read :cached) :bytes 1) ((:cpu :hash) :bytes 1)))))))
  :today ((:blit ((:gpu :copy :device) :bytes 1))
          (:hash :when :frame-hashes ((:gpu :copy :device) :bytes 1) ((:cpu :read :cached) :bytes 1)
                 ((:cpu :hash) :bytes 1))))
;; the plan is today's: the image is the GPU's, the swapchain's layout needs the blit, the CPU's hash a copy to
;; cached memory (the in-place read is refused: the CPU cannot reach the image)
(bufplan-table :vk 'gs-picture)

;; ---- sw: the CPU's output in cached memory, RGBA bytes; the window wants BGRX -------------------------------
(define-buffer-host :sw
  :memories ((:system :where :host :cpu :cached :gpu :none))
  :rates (((:cpu :read :cached) nil) ((:cpu :write :cached) nil) ((:cpu :swap) nil) ((:cpu :hash) nil)
          ((:call :ffi) nil))
  :classes (:frame-hashes)
  :in-flight 1)
(define-buffer :sw swg-out :memory :system :writer :cpu :ring 3 :layouts (((:xb24 :linear))))
(define-buffer-flow :sw gs-picture :from swg-out :bytes 1146880
  :consumers ((:screen
               :options ((:shm :via :copy :layouts ((:xr24 :linear))
                               :convert (((:xb24 :linear) ((:cpu :swap) :bytes 1)))
                               :terms (((:cpu :read :cached) :bytes 1) ((:cpu :write :cached) :bytes 1)
                                       ((:call :ffi) :n 1))
                               :reads-source t)))
              (:hash :when :frame-hashes
               :options ((:in-place :via :in-place :layouts ((:xr24 :linear) (:xb24 :linear))
                                    :terms (((:cpu :read :cached) :bytes 1) ((:cpu :hash) :bytes 1) ((:call :ffi) :n 1))
                                    :reads-source t))))
  :today ((:out-to-screen ((:cpu :read :cached) :bytes 1) ((:call :ffi) :words 1) ((:cpu :write :cached) :bytes 1)
                          ((:cpu :swap) :bytes 1))
          (:hash :when :frame-hashes ((:cpu :read :cached) :bytes 1) ((:call :ffi) :words 1) ((:cpu :hash) :bytes 1))))
;; a conversion the window forces (the swap), one span; the hash fused into it
(bufplan-table :sw 'gs-picture)

;; ---- Adreno: the CPU's picture goes through a write-combined buffer to the 2D engine and a scanout buffer ----
;; the scanout's layout is a weight, the backend's: UBWC is fetched for less than linear (relative, not measured)
(define-buffer-host :adreno
  :memories ((:system :where :host :cpu :cached :gpu :none) (:host-wc :where :host :cpu :wc :gpu :local))
  :rates (((:cpu :read :cached) nil) ((:cpu :write :wc) nil) ((:cpu :hash) nil) ((:call :ffi) nil)
          ((:gpu :2d :ubwc) 1) ((:gpu :2d :linear) 2))
  :classes (:frame-hashes)
  :in-flight 1)
(define-buffer :adreno swg-out :memory :system :writer :cpu :ring 3 :layouts (((:xb24 :linear))))
(define-buffer-flow :adreno gs-picture :from swg-out :bytes 1146880
  :consumers ((:screen
               :options ((:scanout-ubwc :via :copy
                                        :convert (((:xb24 :linear) ((:gpu :2d :ubwc) :bytes 1)))
                                        :terms (((:cpu :read :cached) :bytes 1) ((:cpu :write :wc) :bytes 1)
                                                ((:call :ffi) :n 1))
                                        :reads-source t)
                         (:scanout-linear :via :copy
                                          :convert (((:xb24 :linear) ((:gpu :2d :linear) :bytes 1)))
                                          :terms (((:cpu :read :cached) :bytes 1) ((:cpu :write :wc) :bytes 1)
                                                  ((:call :ffi) :n 1))
                                          :reads-source t)))
              (:hash :when :frame-hashes
               :options ((:in-place :via :in-place :layouts ((:xb24 :linear))
                                    :terms (((:cpu :read :cached) :bytes 1) ((:cpu :hash) :bytes 1) ((:call :ffi) :n 1))
                                    :reads-source t))))
  :today ((:out-to-wc ((:cpu :read :cached) :bytes 1) ((:call :ffi) :words 1) ((:cpu :write :wc) :bytes 1))
          (:2d-to-scanout ((:gpu :2d :ubwc) :bytes 1))
          (:hash :when :frame-hashes ((:cpu :read :cached) :bytes 1) ((:call :ffi) :words 1) ((:cpu :hash) :bytes 1))))
;; the native scanout layout (UBWC) by its weight, the CPU's pass one span, the hash fused into it
(bufplan-table :adreno 'gs-picture)

;; ---- the check on its own: what it catches --------------------------------------------------------------------
(defun check (title depth in-flight hold ob)
  (format t "check ~A: ~(~A~)~{ ~A~}~%" title (car (bufplan-check depth in-flight hold ob))
          (cdr (bufplan-check depth in-flight hold ob))))
(check "ring 3, 3 in flight, read at retire" 3 3 0 '(:fence-before-read :release-before-reuse))
(check "the same, the read not waiting for the fence" 3 3 0 '(:release-before-reuse))
(check "the same, the slot written again without waiting for the reader" 3 3 0 '(:fence-before-read))
(check "a window that holds a frame, ring of 1" 1 1 1 '(:fence-before-read :release-before-reuse))
(check "a window that holds a frame, ring of 2" 2 1 1 '(:fence-before-read :release-before-reuse))

;; ---- what the backend's code writes --------------------------------------------------------------------------
;; one clause a way; with no test when the plan is the same in every class, a switch on the class when not
(defun show-way ()
  (bufplan-case (:amdgpu gs-picture :screen) (:dmabuf "dmabuf") (:shm "shm") (:today "today")))
(defun hash-way ()
  (bufplan-case (:amdgpu gs-picture :hash) (:fused "fused") (:in-place "in place") (:inactive "off")))
(dotimes (c 4)
  (bufplan-set-class :amdgpu :window-dmabuf (logand c 1))
  (bufplan-set-class :amdgpu :frame-hashes (ash c -1))
  (format t "amdgpu class ~D: screen ~A, hash ~A~%" c (show-way) (hash-way)))
;; each clause's body once in an expansion: a choice that follows one fact tests its bit; else the classes of a
;; clause are grouped in one CASE arm, the last group the fallthrough
(defun copies (x tree)
  (cond ((equal x tree) 1) ((consp tree) (+ (copies x (car tree)) (copies x (cdr tree)))) (t 0)))
(let ((e (macroexpand-1 '(bufplan-case (:amdgpu gs-picture :hash) (:fused "fused") (:in-place "in place")
                                       (:inactive "off")))))
  (format t "hash: ~S~%  copies: fused ~D, in place ~D, off ~D~%" e (copies "fused" e) (copies "in place" e)
          (copies "off" e)))
(let ((e (bufplan-class-switch (bufplan-host :amdgpu) '(:a :b :b :c) (lambda (k) (list :body k)))))
  (format t "three ways over four classes: ~S~%  copies: a ~D, b ~D, c ~D~%" e (copies '(:body :a) e)
          (copies '(:body :b) e) (copies '(:body :c) e)))

;;;; ---- copies: the engine by size (PR 2) ------------------------------------------------------------------------
;;;; The GS's pages between the machine's copy (gsm-mem, a Lisp array: the GPU cannot reach it) and the GPU's: up
;;;; (a CPU copy into the upload ring, 8 KiB a page to the whole 4 MiB) and back (a CPU copy out of the readback
;;;; buffer). Today both go word by word, a call a word (2048 a page); a span copy is one call a run of pages,
;;;; the same bytes. No rate is measured, and none is needed: the span is no more in every term.

(defmacro declare-pages (host span)
  "amdgpu's page copies on HOST, SPAN: whether the map's span copy is written"
  `(progn
     (define-buffer-host ,host
       :memories ((:host-cached :where :host :cpu :cached :gpu :remote)
                  (:device :where :device :cpu :none :gpu :local)
                  (:system :where :host :cpu :cached :gpu :none))
       :rates (((:cpu :read :system) nil) ((:cpu :read :host-cached) nil) ((:cpu :write :system) nil)
               ((:cpu :write :host-cached) nil) ((:call :ffi) nil) ((:gpu :read :host-cached) nil) ((:gpu :dispatch) nil))
       ;; the compute ring cannot use the CP's DMA (it stalls there): the copy engine is the host's, not usable
       :engines ((:cpu-copy) (:gpu-compute) (:gpu-copy :available nil) (:inline-write :max-bytes 1024))
       :in-flight 3)
     (define-buffer ,host gsm-mem :memory :system :writer :cpu :ring 1)
     (define-buffer ,host upload :memory :host-cached :writer :cpu :ring 3)
     (define-buffer ,host readback :memory :host-cached :writer :gpu :ring 1)
     (define-buffer ,host mem :memory :device :writer :gpu :ring 1)
     ;; amframe's fill path: allocated at open, read by no flow
     (define-buffer ,host fill-target :memory :device :writer :gpu :ring 1)
     (define-buffer ,host fill-out :memory :host-cached :writer :gpu :ring 1)
     (define-buffer-copy ,host gs-pages-up :from gsm-mem :to upload :bytes (8192 4194304)
       :options ((:word :engine :cpu-copy
                        :terms (((:cpu :read :src) :bytes 1) ((:cpu :write :dst) :bytes 1) ((:call :ffi) :words 1)))
                 (:span :engine :cpu-copy :available ,span
                        :terms (((:cpu :read :src) :bytes 1) ((:cpu :write :dst) :bytes 1) ((:call :ffi) :n 1)))
                 ;; the rect copy reading gsm-mem in place: once it is imported (PR 4)
                 (:in-place :engine :gpu-compute :terms (((:gpu :read :src) :bytes 1))))
       :today :word)
     ;; the rect copy of the dirty rows from the upload ring into device memory: a compute copy today; the CP's
     ;; DMA is not usable on the compute ring, and a run of rows is more than the command stream takes
     (define-buffer-copy ,host gs-rows-up :from upload :to mem :bytes (4096 4194304)
       :options ((:rect :engine :gpu-compute :terms (((:gpu :read :src) :bytes 1) ((:gpu :dispatch) :n 1)))
                 (:dma :engine :gpu-copy :terms (((:gpu :copy :src) :bytes 1)))
                 (:inline :engine :inline-write :terms (((:inline :write) :bytes 1))))
       :today :rect)
     (define-buffer-copy ,host gs-pages-back :from readback :to gsm-mem :bytes (8192 4194304)
       :options ((:word :engine :cpu-copy
                        :terms (((:cpu :read :src) :bytes 1) ((:cpu :write :dst) :bytes 1) ((:call :ffi) :words 1)))
                 (:span :engine :cpu-copy :available ,span
                        :terms (((:cpu :read :src) :bytes 1) ((:cpu :write :dst) :bytes 1) ((:call :ffi) :n 1))))
       :today :word)))
;; today: the span is not written, word by word stays
(declare-pages :amdgpu-pages nil)
(bufplan-copy-table :amdgpu-pages 'gs-pages-up)
(bufplan-copy-table :amdgpu-pages 'gs-rows-up)
(bufplan-copy-table :amdgpu-pages 'gs-pages-back)
(format t "amdgpu-pages unread:~{ ~(~A~)~}~%" (bufplan-unread-buffers :amdgpu-pages))
;; once the map's span copy is written: the span, chosen without a rate
(declare-pages :amdgpu-span t)
(bufplan-copy-table :amdgpu-span 'gs-pages-up)
(bufplan-copy-table :amdgpu-span 'gs-pages-back)

;; ---- Vulkan: the upload's memory is the run's (cached on an iGPU or lavapipe, write-combined on a dGPU) ----------
;; its put32 a word today; its span put is written (host-vkp-put-span); its span get is not
(define-buffer-host :vk-pages
  :memories ((:host-wc :where :host :cpu :wc :gpu :remote) (:host-cached :where :host :cpu :cached :gpu :remote)
             (:system :where :host :cpu :cached :gpu :none))
  :rates (((:cpu :read :system) nil) ((:cpu :read :host-cached) nil) ((:cpu :write :host-wc) nil)
          ((:cpu :write :host-cached) nil) ((:cpu :write :system) nil) ((:call :ffi) nil))
  :classes (:upload-cached)
  :engines ((:cpu-copy) (:gpu-copy) (:gpu-compute))
  :in-flight 2)
(define-buffer :vk-pages gsm-mem :memory :system :writer :cpu :ring 1)
(define-buffer :vk-pages upload :memory (:if :upload-cached :host-cached :host-wc) :writer :cpu :ring 2)
(define-buffer :vk-pages wb :memory :host-cached :writer :gpu :ring 1)
(define-buffer-copy :vk-pages gs-pages-up :from gsm-mem :to upload :bytes (8192 4194304)
  :options ((:put32 :engine :cpu-copy
                    :terms (((:cpu :read :src) :bytes 1) ((:cpu :write :dst) :bytes 1) ((:call :ffi) :words 1)))
            (:put-span :engine :cpu-copy
                       :terms (((:cpu :read :src) :bytes 1) ((:cpu :write :dst) :bytes 1) ((:call :ffi) :n 1))))
  :today :put32)
(define-buffer-copy :vk-pages gs-pages-back :from wb :to gsm-mem :bytes (8192 4194304)
  :options ((:get :engine :cpu-copy
                  :terms (((:cpu :read :src) :bytes 1) ((:cpu :write :dst) :bytes 1) ((:call :ffi) :words 1)))
            (:get-span :engine :cpu-copy :available nil
                       :terms (((:cpu :read :src) :bytes 1) ((:cpu :write :dst) :bytes 1) ((:call :ffi) :n 1))))
  :today :get)
;; the span in both classes (the store's rate differs, the choice does not); the get stays a word at a time
(bufplan-copy-table :vk-pages 'gs-pages-up)
(bufplan-copy-table :vk-pages 'gs-pages-back)

;; ---- i915: one write-combined buffer; its readback is a CPU read of it ---------------------------------------
(define-buffer-host :i915
  :memories ((:host-wc :where :host :cpu :wc :gpu :local) (:system :where :host :cpu :cached :gpu :none))
  :rates (((:cpu :read :host-wc) nil) ((:cpu :write :system) nil) ((:call :ffi) nil))
  :engines ((:cpu-copy) (:gpu-compute))
  :in-flight 1)
(define-buffer :i915 data :memory :host-wc :writer :gpu :ring 1)
(define-buffer :i915 rb :memory :system :writer :cpu :ring 1)
(define-buffer-copy :i915 gs-pages-back :from data :to rb :bytes (8192 4194304)
  :options ((:word :engine :cpu-copy
                   :terms (((:cpu :read :src) :bytes 1) ((:cpu :write :dst) :bytes 1) ((:call :ffi) :words 1))))
  :today :word)
;; today's way is named for the fact it breaks; with no other memory declared, there is no plan
(bufplan-copy-table :i915 'gs-pages-back)

;; ---- an engine by size, measured: the numbers here are the test's -------------------------------------------
;; a stage from cached host memory into device memory: in the command stream (up to 1 KiB), by the copy engine,
;; or by a compute copy (today). The compute copy's rates are not measured: today's stays, and the plan names them
(defmacro declare-stage (read dispatch)
  `(progn
     (define-buffer-host :stage
       :memories ((:host-cached :where :host :cpu :cached :gpu :remote) (:device :where :device :cpu :none :gpu :local))
       :rates (((:inline :write) 2000) ((:submit :packet) 200000000)
               ((:gpu :copy :host-cached) 60000) ((:gpu :copy-launch) 2000000000)
               ((:gpu :read :host-cached) ,read) ((:gpu :dispatch) ,dispatch))
       :engines ((:cpu-copy) (:gpu-copy) (:gpu-compute) (:inline-write :max-bytes 1024))
       :in-flight 2)
     (define-buffer :stage staging :memory :host-cached :writer :cpu :ring 2)
     (define-buffer :stage target :memory :device :writer :gpu :ring 1)
     (define-buffer-copy :stage stage :from staging :to target :bytes (4 4194304)
       :options ((:inline :engine :inline-write :terms (((:inline :write) :bytes 1) ((:submit :packet) :n 1)))
                 (:copy-engine :engine :gpu-copy :terms (((:gpu :copy :src) :bytes 1) ((:gpu :copy-launch) :n 1)))
                 (:compute :engine :gpu-compute :terms (((:gpu :read :src) :bytes 1) ((:gpu :dispatch) :n 1)))
                 (:cpu :engine :cpu-copy :terms (((:cpu :write :dst) :bytes 1))))
       :today :compute)))
(declare-stage nil nil)
(bufplan-copy-table :stage 'stage)
;; today's compute copy, timed by the backend's clock: 5 us + 0.05 ns a byte; the others counted
(bufplan-counters-reset)
(bufplan-sample (:stage stage :compute) 100000 10000)
(bufplan-sample (:stage stage :compute) 1000000 55000)
(bufplan-sample (:stage stage :compute) 2000000 105000)
(bufplan-count (:stage stage :inline) 512)
(bufplan-count (:stage stage :inline) 256)
(bufplan-count (:amdgpu gs-picture :screen :shm) 1146880)
(bufplan-count (:amdgpu gs-picture :today :hash) 1146880)
(bufplan-counter-report)
;; the measured rates written into the host: the thresholds fall out where the lines cross
(declare-stage 50000 5000000000)
(bufplan-copy-table :stage 'stage)
(defun stage-way (n)
  (bufplan-copy-case (:stage stage n) (:inline "inline") (:copy-engine "copy engine") (:compute "compute")
                     (:cpu "cpu")))
(dolist (n '(4 1024 1025 300000 300001 4194304))
  (format t "stage ~D bytes: ~A~%" n (stage-way n)))
;; a copy one option takes at every size: no test
(format t "pages up: ~S~%"
        (car (last (macroexpand-1 '(bufplan-copy-case (:amdgpu-span gs-pages-up n) (:word 1) (:span 2) (:in-place 3))))))

;; ---- a flow nothing reads in a class is elided ----------------------------------------------------------------
(define-buffer-host :headless
  :memories ((:host-cached :where :host :cpu :cached :gpu :remote))
  :rates (((:cpu :read :cached) nil) ((:cpu :hash) nil))
  :classes (:frame-hashes)
  :in-flight 1)
(define-buffer :headless out :memory :host-cached :writer :gpu :ring 2 :layouts (((:xb24 :linear))))
(define-buffer-flow :headless gs-picture :from out :bytes 1146880
  :consumers ((:hash :when :frame-hashes
               :options ((:in-place :via :in-place :layouts ((:xb24 :linear))
                                    :terms (((:cpu :read :cached) :bytes 1) ((:cpu :hash) :bytes 1))
                                    :reads-source t))))
  :today ((:hash :when :frame-hashes ((:cpu :read :cached) :bytes 1) ((:cpu :hash) :bytes 1))))
(bufplan-table :headless 'gs-picture)
;; a copy whose plan is the same in both classes (Vulkan's pages up: the span, the store's rate differs): one body
(let ((e (macroexpand-1 '(bufplan-copy-case (:vk-pages gs-pages-up n) (:put32 "put32") (:put-span "span")))))
  (format t "vk pages up: ~S, span ~D~%" (car (last e)) (copies "span" e)))

;;;; ---- CPU reads of a buffer: shadows (PR 3) ---------------------------------------------------------------------
;;;; The upload ring is written by the CPU and read by the GPU, and read back by the CPU in two places: the 7
;;;; parameter words of each dispatch, copied from upload into its kernel arguments (a value, 28 bytes), and the
;;;; hash of each uploaded row, which skips the rect copy into device memory when the row is unchanged (a check;
;;;; its hit rate after any draw is 0: every dispatch clears the digests). A frame here: 1000 dispatches, 64 pages
;;;; of rows (the test's). A CPU read makes write-combined memory illegal; a shadow (the writer keeps the words in a
;;;; CPU array too) or a dropped check makes the buffer write-only, and :host-wc legal.

(defmacro declare-upload (host rates)
  `(progn
     (define-buffer-host ,host
       :memories ((:host-cached :where :host :cpu :cached :gpu :remote) (:host-wc :where :host :cpu :wc :gpu :remote)
                  (:system :where :host :cpu :cached :gpu :none))
       :rates ,rates
       :engines ((:cpu-copy) (:gpu-compute) (:inline-write :max-bytes 1024))
       :in-flight 3)
     (define-buffer ,host upload :memory (:any-of :host-cached :host-wc) :writer :cpu :ring 3 :bytes 2097152
       :access (((:cpu :write :mem) :bytes 1) ((:gpu :read :mem) :bytes 1))
       :cpu-reads ((:param-words :kind :value :bytes 28 :count 1000
                                 :terms (((:cpu :read :mem) :bytes 1) ((:call :ffi) :words 1))
                                 :shadow (((:cpu :write :system) :bytes 1))
                                 :inline (((:inline :write) :bytes 1)))
                   (:row-hash :kind :check :bytes 524288 :hit 0
                              :terms (((:cpu :read :mem) :bytes 1) ((:call :ffi) :words 1) ((:cpu :hash) :bytes 1))
                              :saves (((:gpu :read :mem) :bytes 1) ((:gpu :dispatch) :n 1)))))))
;; nothing measured: the row hash is dropped (it costs a read and saves nothing); the parameter words stay in place
;; on cached memory (a shadow's store against a read: a rate decides); on write-combined memory the words must be
;; shadowed or inline, and which needs a rate: the first, the shadow, and the plan says so. Today's memory stays
(declare-upload :amdgpu-up
  (((:cpu :write :host-cached) nil) ((:cpu :write :host-wc) nil) ((:cpu :read :host-cached) nil)
   ((:gpu :read :host-cached) nil) ((:gpu :read :host-wc) nil) ((:cpu :write :system) nil) ((:cpu :hash) nil)
   ((:call :ffi) nil) ((:inline :write) nil) ((:gpu :dispatch) nil)))
(bufplan-reads-table :amdgpu-up 'upload)
;; measured (the test's numbers): stores to write-combined memory and the GPU's reads of it cheaper than snooped
;; cached memory; a shadow's store cheaper than a read through a call: write-combined, the words shadowed
(declare-upload :amdgpu-up
  (((:cpu :write :host-cached) 100000) ((:cpu :write :host-wc) 60000) ((:cpu :read :host-cached) 100000)
   ((:gpu :read :host-cached) 80000) ((:gpu :read :host-wc) 40000) ((:cpu :write :system) 50000)
   ((:cpu :hash) 300000) ((:call :ffi) 5000000) ((:inline :write) 2000000) ((:gpu :dispatch) 5000000000)))
(bufplan-reads-table :amdgpu-up 'upload)
(format t "amdgpu-up: memory ~A, words ~A, rows ~A~%"
        (bufplan-memory-case (:amdgpu-up upload) (:host-cached "cached") (:host-wc "wc"))
        (bufplan-read-case (:amdgpu-up upload :param-words) (:in-place "in place") (:shadow "shadow") (:inline "inline"))
        (bufplan-read-case (:amdgpu-up upload :row-hash) (:in-place "hashed") (:drop "dropped")))

;; ---- i915: one write-combined buffer; today both reads are CPU reads of it ---------------------------------------
(define-buffer-host :i915-up
  :memories ((:host-wc :where :host :cpu :wc :gpu :local) (:system :where :host :cpu :cached :gpu :none))
  :rates (((:cpu :write :host-wc) nil) ((:gpu :read :host-wc) nil) ((:cpu :read :host-wc) nil)
          ((:cpu :write :system) nil) ((:cpu :hash) nil) ((:call :ffi) nil) ((:gpu :dispatch) nil))
  :engines ((:cpu-copy) (:gpu-compute))
  :in-flight 1)
(define-buffer :i915-up data :memory :host-wc :writer :cpu :ring 1 :bytes 2097152
  :access (((:cpu :write :mem) :bytes 1) ((:gpu :read :mem) :bytes 1))
  :cpu-reads ((:param-words :kind :value :bytes 28 :count 1000
                            :terms (((:cpu :read :mem) :bytes 1) ((:call :ffi) :words 1))
                            :shadow (((:cpu :write :system) :bytes 1)))
              (:row-hash :kind :check :bytes 524288 :hit 0
                         :terms (((:cpu :read :mem) :bytes 1) ((:call :ffi) :words 1) ((:cpu :hash) :bytes 1))
                         :saves (((:gpu :read :mem) :bytes 1) ((:gpu :dispatch) :n 1)))))
;; both forced by the fact, no rate needed: the words shadowed, the hash dropped
(bufplan-reads-table :i915-up 'data)
(format t "i915: words ~A, rows ~A~%"
        (bufplan-read-case (:i915-up data :param-words) (:shadow "shadow"))
        (bufplan-read-case (:i915-up data :row-hash) (:drop "dropped")))

;;;; ---- Imports: the GS's pages copied in place (PR 4) -----------------------------------------------------------
;;;; The GS's memory (gsm-mem, 4 MiB) is the guest's: a Lisp array the CPU writes, the GPU cannot reach. Imported
;;;; (its pages pinned and made GPU-visible where they are: a userptr on amdgpu, host memory on Vulkan), the rect
;;;; copy reads the dirty pages in place instead of through the upload ring, and a readback writes them in place.
;;;; Two hazards a copy's snapshot hid: the GPU reads a page when the copy runs, not when it is queued, and a run
;;;; written back across a page newer on the CPU would overwrite it. The plan names what each import obliges and
;;;; the check proves it for every interleaving up to the in-flight depth.

(defmacro declare-import (host &key (available nil) (align nil) (size 4194304) (truth nil) (ops nil) rates)
  `(progn
     (define-buffer-host ,host
       :memories ((:host-cached :where :host :cpu :cached :gpu :remote)
                  (:system :where :host :cpu :cached :gpu :none)
                  (:userptr :where :host :cpu :cached :gpu :remote :from :system :align 4096 :limit 4194304
                            :ops ,ops :available ,available))
       :rates ,(or rates
                   '(((:cpu :read :system) nil) ((:cpu :write :system) nil) ((:cpu :read :host-cached) nil)
                     ((:cpu :write :host-cached) nil) ((:call :ffi) nil) ((:gpu :read :userptr) nil)
                     ((:gpu :write :userptr) nil) ((:gpu :dispatch) nil)))
       :engines ((:cpu-copy) (:gpu-compute))
       :in-flight 3)
     (define-buffer ,host gsm-mem :memory :system :writer :cpu :ring 1 :size ,size :align ,align :truth ,truth)
     (define-buffer ,host upload :memory :host-cached :writer :cpu :ring 3)
     (define-buffer ,host readback :memory :host-cached :writer :gpu :ring 1)
     ;; the dirty pages up: by span, or read in place by the rect copy (one dispatch)
     (define-buffer-copy ,host gs-pages-up :from gsm-mem :to upload :bytes (8192 4194304)
       :options ((:span :engine :cpu-copy
                        :terms (((:cpu :read :src) :bytes 1) ((:cpu :write :dst) :bytes 1) ((:call :ffi) :n 1)))
                 (:in-place :engine :gpu-compute :import :src
                            :terms (((:gpu :read :src) :bytes 1) ((:gpu :dispatch) :n 1))))
       :today :span)
     ;; the wanted pages back: by span from the readback buffer, or written by the GPU into the pages in place
     (define-buffer-copy ,host gs-pages-back :from readback :to gsm-mem :bytes (8192 4194304)
       :options ((:span :engine :cpu-copy
                        :terms (((:cpu :read :src) :bytes 1) ((:cpu :write :dst) :bytes 1) ((:call :ffi) :n 1)))
                 (:in-place :engine :gpu-compute :import :dst
                            :terms (((:gpu :write :dst) :bytes 1) ((:gpu :dispatch) :n 1))))
       :today :span)))
;; today: the kernel driver's userptr is not written: both copies by span
(declare-import :amdgpu-import :truth (:two-owners gs-newer))
(bufplan-copy-table :amdgpu-import 'gs-pages-up)
(bufplan-copy-table :amdgpu-import 'gs-pages-back)
;; userptr written, the GS's memory not page-aligned: refused, and why
(declare-import :amdgpu-import :available t)
(bufplan-copy-table :amdgpu-import 'gs-pages-up)
;; aligned, but who holds each page's truth not declared: a readback in place is refused (it could overwrite a page
;; newer on the CPU), the read in place is not
(declare-import :amdgpu-import :available t :align 4096)
(bufplan-copy-table :amdgpu-import 'gs-pages-back)
;; aligned, its truth the GS's (its newer-page bitmap): legal; with nothing measured a rate decides, today's stays,
;; and the table says what in place would oblige, proved
(declare-import :amdgpu-import :available t :align 4096 :truth (:two-owners gs-newer))
(bufplan-copy-table :amdgpu-import 'gs-pages-up)
(bufplan-copy-table :amdgpu-import 'gs-pages-back)
(format t "amdgpu-import: wait ~S, older ~S, imported ~S~%"
        (bufplan-copy-obliged (:amdgpu-import gs-pages-up) :wait-before-cpu-write)
        (bufplan-copy-obliged (:amdgpu-import gs-pages-back) :older-pages-only)
        (bufplan-imported (:amdgpu-import gsm-mem)))
;; measured (the test's numbers): a dispatch's launch against a call's, the GPU's reads of snooped pages cheaper
;; than the CPU's read and store: by span below the derived size, in place above it
(declare-import :amdgpu-import :available t :align 4096 :truth (:two-owners gs-newer)
  :rates (((:cpu :read :system) 100000) ((:cpu :write :system) 100000) ((:cpu :read :host-cached) 100000)
          ((:cpu :write :host-cached) 100000) ((:call :ffi) 5000000) ((:gpu :read :userptr) 50000)
          ((:gpu :write :userptr) 50000) ((:gpu :dispatch) 5000000000)))
(bufplan-copy-table :amdgpu-import 'gs-pages-up)
(bufplan-copy-table :amdgpu-import 'gs-pages-back)
(format t "amdgpu-import measured: wait ~S, older ~S, imported ~S~%"
        (bufplan-copy-obliged (:amdgpu-import gs-pages-up) :wait-before-cpu-write)
        (bufplan-copy-obliged (:amdgpu-import gs-pages-back) :older-pages-only)
        (bufplan-imported (:amdgpu-import gsm-mem)))
(defun import-way (n) (bufplan-copy-case (:amdgpu-import gs-pages-up n) (:span "span") (:in-place "in place")))
(dolist (n '(8192 33300 33301 4194304)) (format t "pages up ~D bytes: ~A~%" n (import-way n)))
;; an import that is not coherent (an ARM SoC's pages: a clean before the GPU reads, an invalidate before the CPU
;; reads what the GPU wrote): the operations join the obligations
(declare-import :soc-import :available t :align 4096 :truth (:two-owners gs-newer) :ops (:clean :inv)
  :rates (((:cpu :read :system) 100000) ((:cpu :write :system) 100000) ((:cpu :read :host-cached) 100000)
          ((:cpu :write :host-cached) 100000) ((:call :ffi) 5000000) ((:gpu :read :userptr) 50000)
          ((:gpu :write :userptr) 50000) ((:gpu :dispatch) 5000000000)))
(bufplan-copy-table :soc-import 'gs-pages-back)

;; ---- Vulkan: host memory imported only where the device has the extension (a class) ------------------------------
(define-buffer-host :vk-import
  :memories ((:host-cached :where :host :cpu :cached :gpu :remote) (:system :where :host :cpu :cached :gpu :none)
             (:host-import :where :host :cpu :cached :gpu :remote :from :system :align 4096 :when :host-import))
  :rates (((:cpu :read :system) nil) ((:cpu :write :host-cached) nil) ((:call :ffi) nil)
          ((:gpu :read :host-import) nil) ((:gpu :dispatch) nil))
  :classes (:host-import)
  :engines ((:cpu-copy) (:gpu-compute))
  :in-flight 2)
(define-buffer :vk-import gsm-mem :memory :system :writer :cpu :ring 1 :size 4194304 :align 4096
  :truth (:two-owners gs-newer))
(define-buffer :vk-import upload :memory :host-cached :writer :cpu :ring 2)
(define-buffer-copy :vk-import gs-pages-up :from gsm-mem :to upload :bytes (8192 4194304)
  :options ((:put-span :engine :cpu-copy
                       :terms (((:cpu :read :src) :bytes 1) ((:cpu :write :dst) :bytes 1) ((:call :ffi) :n 1)))
            (:in-place :engine :gpu-compute :import :src
                       :terms (((:gpu :read :src) :bytes 1) ((:gpu :dispatch) :n 1))))
  :today :put-span)
(bufplan-copy-table :vk-import 'gs-pages-up)

;; ---- the check: each obligation is needed (the interleaving that fails without it) -------------------------------
(dolist (c '((:read nil) (:read (:wait-before-cpu-write))
             (:write nil) (:write (:wait-before-cpu-write)) (:write (:older-pages-only))
             (:write (:older-pages-only :wait-before-cpu-write))))
  (format t "in place ~(~A~), obliged~{ ~(~A~)~}~A: ~A~%" (first c) (second c) (if (second c) "" " nothing")
          (bufplan-check-string (bufplan-check-in-place (first c) 3 (second c)))))

;;;; ---- Rings of submissions: early flushes without a wait (PR 5) ------------------------------------------------
;;;; amdgpu's command stream (IB), kernel arguments and uploads are per-slot slices of a ring of 3 (gputrack's
;;;; budget for a 4 MiB GS: 256 KiB, 64 KiB, 2 MiB). An early flush submits the slot and takes the next whole
;;;; one: a heavy frame of 8 submissions fills the ring and waits on the oldest in the middle of the frame. A byte
;;;; ring gives each submission its own bytes (the IB at a 256-byte offset), freed at its own fence.

(defmacro declare-rings (host &key (flushes 8) (bytes-available t) (table nil))
  `(progn
     (define-buffer-host ,host
       :memories ((:host-cached :where :host :cpu :cached :gpu :remote))
       :rates nil
       :in-flight 3 ,@(and table `(:submit-table ,table)))
     (define-buffer ,host ib :memory :host-cached :writer :cpu :ring 3 :lifetime :submit :peak 262144
       :flushes ,flushes :granule 256 :bytes-available ,bytes-available)
     (define-buffer ,host kernarg :memory :host-cached :writer :cpu :ring 3 :lifetime :submit :peak 65536
       :flushes ,flushes :granule 256 :bytes-available ,bytes-available)
     (define-buffer ,host upload :memory :host-cached :writer :cpu :ring 3 :lifetime :submit :peak 2097152
       :flushes ,flushes :granule 4096 :bytes-available ,bytes-available)))
;; a frame of one submission: the slots never wait beyond the frame's own throttle; a tie keeps today's
(declare-rings :rings :flushes 1)
(bufplan-ring-table :rings 'ib)
;; 8 submissions a frame, the IB offset not written: the slots stay, and the table shows their waits
(declare-rings :rings :bytes-available nil)
(bufplan-ring-table :rings 'ib)
;; written, 16 submissions a frame and a submit table of 32 fences (Mesa's depth) where 48 are in flight: the
;; table's waits
(declare-rings :rings :flushes 16 :table 32)
(bufplan-ring-table :rings 'ib)
;; written, the table the plan sizes: no wait beyond the frame's
(declare-rings :rings)
(dolist (b '(ib kernarg upload)) (bufplan-ring-table :rings b))
(format t "rings: ib ~A ~D bytes, ~D fences; upload ~D bytes~%"
        (bufplan-ring-case (:rings ib) (:slots "slots") (:bytes "bytes"))
        (bufplan-ring-size (:rings ib)) (bufplan-ring-fences (:rings ib)) (bufplan-ring-size (:rings upload)))

;;;; ---- Written in place: the GS's queue and batch records (PR 6) -------------------------------------------------
;;;; The transfer queue (gv-buf, up to 2 MiB) and the batch records (gv-recs, 208 bytes a primitive; here 10712
;;;; primitives, 2228224 bytes) are written by the CPU into Lisp arrays and copied into GPU-visible memory each
;;;; batch. Written in place, the CPU writes them straight into the ring the GPU reads. Every invocation of a batch
;;;; reads the records (here 64 a record): where they live weighs that many reads. Device memory mapped through
;;;; the BAR is legal only where the run finds all of it visible (a class) and within the share a buffer may take.

(defmacro declare-wip (host &key rates (writes :seq) (recs-size 2228224) (limit 268435456))
  `(progn
     (define-buffer-host ,host
       :memories ((:host-cached :where :host :cpu :cached :gpu :remote) (:host-wc :where :host :cpu :wc :gpu :remote)
                  (:device-mapped :where :device :cpu :wc :gpu :local :limit ,limit :when :vram-visible)
                  (:system :where :host :cpu :cached :gpu :none))
       :rates ,(or rates
                   '(((:cpu :write :host-cached) nil) ((:cpu :write :host-wc) nil) ((:cpu :write :device-mapped) nil)
                     ((:cpu :read :system) nil) ((:cpu :read :host-cached) nil) ((:cpu :write :system) nil)
                     ((:gpu :read :host-cached) nil) ((:gpu :read :host-wc) nil) ((:gpu :read :device-mapped) nil)
                     ((:call :ffi) nil)))
       :classes (:vram-visible)
       :engines ((:cpu-copy) (:gpu-compute))
       :in-flight 3)
     (define-buffer ,host gv-buf :memory :system :writer :cpu :ring 1 :writes ,writes)
     ;; the queue's last word is held for the next queue: read back once a queue (the tail word), or kept in a
     ;; scalar the writer also stores
     (define-buffer ,host upload :memory (:any-of :host-cached :host-wc) :writer :cpu :ring 3 :bytes 2097152
       :access (((:cpu :write :mem) :bytes 1) ((:gpu :read :mem) :bytes 1))
       :cpu-reads ((:tail-word :kind :value :bytes 8 :terms (((:cpu :read :mem) :bytes 1) ((:call :ffi) :n 1))
                               :shadow (((:cpu :write :system) :bytes 1)))))
     (define-buffer ,host gv-recs :memory :system :writer :cpu :ring 1)
     (define-buffer ,host recs :memory (:any-of :host-cached :host-wc :device-mapped) :writer :cpu :ring 3
       :bytes 2228224 :size ,recs-size
       :access (((:cpu :write :mem) :bytes 1) ((:gpu :read :mem) :bytes 64)))
     (define-buffer-copy ,host gs-queue-up :from gv-buf :to upload :bytes (8 2097152)
       :options ((:span :engine :cpu-copy
                        :terms (((:cpu :read :src) :bytes 1) ((:cpu :write :dst) :bytes 1) ((:call :ffi) :n 1)))
                 (:in-place :engine :cpu-copy :write-in-place t :terms (((:cpu :write :dst) :bytes 1))))
       :today :span)
     (define-buffer-copy ,host gs-recs-up :from gv-recs :to recs :bytes (208 2228224)
       :options ((:span :engine :cpu-copy
                        :terms (((:cpu :read :src) :bytes 1) ((:cpu :write :dst) :bytes 1) ((:call :ffi) :n 1)))
                 (:in-place :engine :cpu-copy :write-in-place t :terms (((:cpu :write :dst) :bytes 1))))
       :today :span)))
;; nothing measured: written in place at every size by dominance (a store against a load, a store and a call);
;; where the upload and the records live needs rates: today's cached memory stays; mapped device memory only
;; where all of it is visible
(declare-wip :wip)
(bufplan-copy-table :wip 'gs-queue-up)
(bufplan-copy-table :wip 'gs-recs-up)
(bufplan-reads-table :wip 'upload)
(bufplan-reads-table :wip 'recs)
;; measured (the test's numbers): the upload write-combined, its tail word shadowed; the records in mapped device
;; memory where it is legal (64 reads an invocation from local memory), write-combined host memory where not
(declare-wip :wip
  :rates (((:cpu :write :host-cached) 100000) ((:cpu :write :host-wc) 60000) ((:cpu :write :device-mapped) 70000)
          ((:cpu :read :system) 100000) ((:cpu :read :host-cached) 100000) ((:cpu :write :system) 50000)
          ((:gpu :read :host-cached) 80000) ((:gpu :read :host-wc) 40000) ((:gpu :read :device-mapped) 10000)
          ((:call :ffi) 5000000)))
(bufplan-reads-table :wip 'upload)
(bufplan-reads-table :wip 'recs)
(bufplan-copy-table :wip 'gs-recs-up)
(format t "wip: upload ~A, tail word ~A, records ~A, queue ~A~%"
        (bufplan-memory-case (:wip upload) (:host-cached "cached") (:host-wc "wc"))
        (bufplan-read-case (:wip upload :tail-word) (:in-place "in place") (:shadow "shadow"))
        (bufplan-memory-case (:wip recs) (:host-cached "cached") (:host-wc "wc") (:device-mapped "device-mapped"))
        (bufplan-copy-case (:wip gs-queue-up 65536) (:span "span") (:in-place "in place")))
;; more records than a buffer may take of the window: mapped device memory refused, and why
(declare-wip :wip :recs-size 536870912
  :rates (((:cpu :write :host-cached) 100000) ((:cpu :write :host-wc) 60000) ((:cpu :write :device-mapped) 70000)
          ((:cpu :read :system) 100000) ((:cpu :read :host-cached) 100000) ((:cpu :write :system) 50000)
          ((:gpu :read :host-cached) 80000) ((:gpu :read :host-wc) 40000) ((:gpu :read :device-mapped) 10000)
          ((:call :ffi) 5000000)))
(bufplan-reads-table :wip 'recs)
;; a source the CPU writes out of order: not written in place into write-combined memory; the span stays
(declare-wip :wip :writes :random
  :rates (((:cpu :write :host-cached) 100000) ((:cpu :write :host-wc) 60000) ((:cpu :write :device-mapped) 70000)
          ((:cpu :read :system) 100000) ((:cpu :read :host-cached) 100000) ((:cpu :write :system) 50000)
          ((:gpu :read :host-cached) 80000) ((:gpu :read :host-wc) 40000) ((:gpu :read :device-mapped) 10000)
          ((:call :ffi) 5000000)))
(bufplan-copy-table :wip 'gs-queue-up)

;;;; ---- Readbacks and present on Vulkan (PR 7) -------------------------------------------------------------------
;;;; A pull reads the wanted pages back from the device's image into the write-back buffer: today the whole span
;;;; from the first wanted page to the last, with one region (V6); by runs, a region a run of wanted pages. The
;;;; picture's hash is taken by the CPU from a slot of the write-back buffer, waited for now or read when the slot
;;;; retires (V10). Headless, the picture is read back only for a dump (V12). Shown, the copied present mode blits
;;;; into a show image and copies that to the swapchain; where the present mode allows, one blit (V11).

(defmacro declare-readback (host &key rates (latency 2))
  `(progn
     (define-buffer-host ,host
       :memories ((:device :where :device :cpu :none :gpu :local) (:host-cached :where :host :cpu :cached :gpu :remote))
       :rates ,(or rates '(((:gpu :copy :host-cached) nil) ((:gpu :region) nil) ((:gpu :submit) nil)
                           ((:cpu :read :cached) nil) ((:cpu :hash) nil) ((:stall :fence) nil)))
       :engines ((:cpu-copy) (:gpu-copy) (:gpu-compute))
       :in-flight 2)
     (define-buffer ,host raster :memory :device :writer :gpu :ring 1)
     (define-buffer ,host wb :memory :host-cached :writer :gpu :ring 2 :layouts (((:rgba8 :linear))))
     ;; the wanted pages: their span in one region, or a region a run (one command either way)
     (define-buffer-copy ,host gs-pull :from raster :to wb :bytes (8192 4194304)
       :options ((:span :engine :gpu-copy :moves :span
                        :terms (((:gpu :copy :dst) :bytes 1) ((:gpu :region) :n 1) ((:gpu :submit) :n 1)))
                 (:runs :engine :gpu-copy :moves :dirty
                        :terms (((:gpu :copy :dst) :bytes 1) ((:gpu :region) :runs 1) ((:gpu :submit) :n 1))))
       :today :span)
     ;; the picture's hash from its slot of the write-back buffer
     (define-buffer-flow ,host gs-hash :from wb :bytes 1146880
       :consumers ((:hash :latency-ok ,latency
                          :options ((:now :via :in-place :layouts ((:rgba8 :linear))
                                          :terms (((:cpu :read :cached) :bytes 1) ((:cpu :hash) :bytes 1)
                                                  ((:stall :fence) :n 1)))
                                    (:at-retire :via :in-place :defer t :layouts ((:rgba8 :linear))
                                                :terms (((:cpu :read :cached) :bytes 1) ((:cpu :hash) :bytes 1))))))
       :today ((:now ((:cpu :read :cached) :bytes 1) ((:cpu :hash) :bytes 1) ((:stall :fence) :n 1))))))
;; the shown picture: copied (blit and copy) or one blit where the present mode lets the blit target the
;; swapchain; headless, the picture read back only for a dump
(define-buffer-host :vk-show
  :memories ((:device :where :device :cpu :none :gpu :local) (:host-cached :where :host :cpu :cached :gpu :remote))
  :rates (((:gpu :blit) nil) ((:gpu :copy :host-cached) nil) ((:stall :fence) nil))
  :classes (:present-direct :frame-dump)
  :engines ((:gpu-copy))
  :in-flight 2)
(define-buffer :vk-show show :memory :device :writer :gpu :ring 2 :layouts (((:rgba8 :optimal))))
(define-buffer-flow :vk-show gs-show :from show :bytes 1146880
  :consumers ((:screen
               :options ((:copied :via :copy :layouts ((:rgba8 :optimal)) :terms (((:gpu :blit) :bytes 2)))
                         (:direct :via :copy :layouts ((:rgba8 :optimal)) :when :present-direct
                                  :terms (((:gpu :blit) :bytes 1))))))
  :today ((:copied ((:gpu :blit) :bytes 2))))
(define-buffer-flow :vk-show gs-dump :from show :bytes 1146880
  :consumers ((:dump :when :frame-dump
               :options ((:readback :via :copy :layouts ((:rgba8 :optimal))
                                    :terms (((:gpu :copy :host-cached) :bytes 1) ((:stall :fence) :n 1))))))
  :today ((:readback ((:gpu :copy :host-cached) :bytes 1) ((:stall :fence) :n 1))))
;; nothing measured: the span stays (a region a run against the clean bytes: a rate decides); the hash read at
;; the slot's retire (the wait's stall dropped, by dominance)
(declare-readback :vk-back)
(bufplan-runs-table :vk-back 'gs-pull)
(bufplan-table :vk-back 'gs-hash)
;; a reader that must see this frame (the reference's check): no deferral
(declare-readback :vk-back :latency 0)
(bufplan-table :vk-back 'gs-hash)
;; one blit where the present mode allows; the dump's readback elided where no dump is asked
(bufplan-table :vk-show 'gs-show)
(bufplan-table :vk-show 'gs-dump)
;; measured (the test's numbers): the run compares the lines at its volumes
(declare-readback :vk-back
  :rates (((:gpu :copy :host-cached) 50000) ((:gpu :region) 2000000000) ((:gpu :submit) 20000000000)
          ((:cpu :read :cached) 100000) ((:cpu :hash) 300000) ((:stall :fence) 500000000000)))
(bufplan-runs-table :vk-back 'gs-pull)
(defun pull-way (span dirty runs) (bufplan-runs-case (:vk-back gs-pull span dirty runs) (:span "span") (:runs "runs")))
;; one run: the same bytes, one region: the span; 2 MiB apart, 16 KiB wanted in two runs: by runs; 256 runs of
;; one page across 2 MiB: their regions cost more than the clean bytes: the span
(dolist (v '((65536 65536 1) (2097152 16384 2) (2097152 2097152 256) (4194304 2097152 256)))
  (format t "pull span ~D, dirty ~D in ~D runs: ~A~%" (first v) (second v) (third v) (apply #'pull-way v)))
;; a region a run that costs nothing beyond the bytes (one command either way): by runs at every volume, no rate
(define-buffer-host :vk-free
  :memories ((:device :where :device :cpu :none :gpu :local) (:host-cached :where :host :cpu :cached :gpu :remote))
  :rates (((:gpu :copy :host-cached) nil) ((:gpu :submit) nil))
  :engines ((:gpu-copy))
  :in-flight 2)
(define-buffer :vk-free raster :memory :device :writer :gpu :ring 1)
(define-buffer :vk-free wb :memory :host-cached :writer :gpu :ring 2)
(define-buffer-copy :vk-free gs-pull :from raster :to wb :bytes (8192 4194304)
  :options ((:span :engine :gpu-copy :moves :span :terms (((:gpu :copy :dst) :bytes 1) ((:gpu :submit) :n 1)))
            (:runs :engine :gpu-copy :moves :dirty :terms (((:gpu :copy :dst) :bytes 1) ((:gpu :submit) :n 1))))
  :today :span)
(bufplan-runs-table :vk-free 'gs-pull)
(format t "vk-free pull: ~S~%"
        (car (last (macroexpand-1 '(bufplan-runs-case (:vk-free gs-pull s d r) (:span "span") (:runs "runs"))))))

;;;; ---- Native layouts on the remaining consumers (PR 8) -----------------------------------------------------------
;;;; amdgpu's picture shader writes linear XR24/XB24; an AMD tiled layout is a row it cannot write yet (no shader
;;;; does), declared with :available nil, not guessed. The display hands out scanout buffers in its fourcc and
;;;; modifier (win_scanout_get): the shader may write one directly (a target), in device memory the CPU does not
;;;; reach. The window imports a dma-buf, or takes the picture into shared memory (a channel swap where the
;;;; layout differs). With frame hashes the CPU hashes the picture: in place from the GTT slice, or, from a target
;;;; it cannot read, through a readback that detiles. The tiled layout's fetch is cheaper for the display (a
;;;; backend weight, relative); a conversion is taken only where a consumer forces it.

(defmacro declare-native (host &key (tiled nil) (rates nil))
  `(progn
     (define-buffer-host ,host
       :memories ((:host-cached :where :host :cpu :cached :gpu :remote)
                  (:scanout :where :device :cpu :none :gpu :local))
       :rates ,(or rates '(((:cpu :read :cached) nil) ((:cpu :write :cached) nil) ((:cpu :swap) nil) ((:cpu :hash) nil)
                           ((:call :ffi) nil) ((:window :import) nil) ((:display :fetch :linear) 2)
                           ((:display :fetch :tiled) 1) ((:gpu :readback) nil) ((:gpu :detile) nil)))
       :classes (:scanout-buffers :frame-hashes)
       :in-flight 3)
     (define-buffer ,host out :memory :host-cached :writer :gpu :ring 3
       :layouts (((:xr24 :linear)) ((:xb24 :linear)) ((:xr24 :amd-tiled) :available ,tiled)))
     (define-buffer-flow ,host gs-picture :from out :bytes 1146880
       :consumers ((:screen
                    :options ((:scanout-tiled :via :target :memory :scanout :when :scanout-buffers :hold 1
                                              :layouts ((:xr24 :amd-tiled)) :terms (((:display :fetch :tiled) :bytes 1)))
                              (:scanout-linear :via :target :memory :scanout :when :scanout-buffers :hold 1
                                               :layouts ((:xr24 :linear)) :terms (((:display :fetch :linear) :bytes 1)))
                              (:dmabuf :via :import :layouts ((:xr24 :linear) (:xb24 :linear)) :hold 1
                                       :terms (((:window :import) :n 1) ((:display :fetch :linear) :bytes 1)))
                              (:shm :via :copy :layouts ((:xr24 :linear))
                                    :convert (((:xb24 :linear) ((:cpu :swap) :bytes 1)))
                                    :terms (((:cpu :read :cached) :bytes 1) ((:cpu :write :cached) :bytes 1)
                                            ((:call :ffi) :n 1) ((:display :fetch :linear) :bytes 1))
                                    :reads-source t)))
                   (:hash :when :frame-hashes
                    :options ((:in-place :via :in-place :layouts ((:xr24 :linear) (:xb24 :linear))
                                         :terms (((:cpu :read :cached) :bytes 1) ((:cpu :hash) :bytes 1) ((:call :ffi) :n 1))
                                         :reads-source t)
                              (:readback :via :copy
                                         :convert (((:xr24 :amd-tiled) ((:gpu :detile) :bytes 1)))
                                         :terms (((:gpu :readback) :bytes 1) ((:cpu :read :cached) :bytes 1)
                                                 ((:cpu :hash) :bytes 1))))))
       :today ((:out-to-screen ((:cpu :read :cached) :bytes 1) ((:call :ffi) :words 1) ((:cpu :write :cached) :bytes 1)
                               ((:display :fetch :linear) :bytes 1))
               (:hash :when :frame-hashes ((:cpu :read :cached) :bytes 1) ((:call :ffi) :words 1) ((:cpu :hash) :bytes 1))))))
;; the tiled layout not writable: where the display hands out scanout buffers, the shader writes one in linear
;; (nothing copied); else a rate decides between the import and the copy. With hashes the CPU cannot read a
;; scanout buffer, and the hash would need a readback: the picture stays where the CPU reads it in place
(declare-native :native)
(bufplan-table :native 'gs-picture)
;; a shader writes the tiled layout: the scanout buffer takes it natively (its fetch weighed below linear); with
;; hashes, the CPU's hash would force a detiling readback, and a plan without a conversion is legal: that one
(declare-native :native :tiled t)
(bufplan-table :native 'gs-picture)
(format t "native screen: ~A~%"
        (bufplan-case (:native gs-picture :screen) (:scanout-tiled "scanout tiled") (:scanout-linear "scanout linear")
                      (:dmabuf "dmabuf") (:shm "shm") (:fused "fused") (:today "today")))

;;;; ---- Adreno: WRITEBACK memory and its cache operations; textures reused by content (PR 9) -----------------------
;;;; On the Adreno the GPU does not snoop the CPU's caches: KGSL memory is write-combined, or WRITEBACK (cached)
;;;; with a clean before the GPU reads what the CPU wrote and an invalidate before the CPU reads what the GPU
;;;; wrote. Today the CPU reads the GPU's sync words back from write-combined memory (Q3). Textures are decoded from
;;;; the guest's memory on every draw (Q4); a texture whose content was decoded before can be reused, found by a
;;;; hash of its source.

(defmacro declare-a8 (host &key (hit 0) rates)
  `(progn
     (define-buffer-host ,host
       :memories ((:host-wc :where :host :cpu :wc :gpu :local)
                  (:host-wb :where :host :cpu :cached :gpu :local :ops (:clean :inv))
                  (:system :where :host :cpu :cached :gpu :none))
       :rates ,(or rates '(((:cpu :read :host-wb) nil) ((:cpu :write :host-wc) nil) ((:cpu :write :host-wb) nil)
                           ((:gpu :read :host-wc) nil) ((:gpu :read :host-wb) nil) ((:gpu :write :host-wb) nil)
                           ((:gpu :write :host-wc) nil) ((:cpu :read :system) nil) ((:cpu :decode) nil)
                           ((:cpu :hash) nil)))
       :engines ((:cpu-copy) (:gpu-compute))
       :in-flight 1)
     ;; the sync words the GPU writes and the CPU reads back every sync
     (define-buffer ,host sync :memory (:any-of :host-wc :host-wb) :writer :gpu :ring 1 :bytes 65536
       :access (((:gpu :write :mem) :bytes 1))
       :cpu-reads ((:sync-words :kind :value :bytes 65536 :terms (((:cpu :read :mem) :bytes 1)))))
     ;; vertices the CPU writes and the GPU reads
     (define-buffer ,host verts :memory (:any-of :host-wc :host-wb) :writer :cpu :ring 1 :bytes 1048576
       :access (((:cpu :write :mem) :bytes 1) ((:gpu :read :mem) :bytes 1)))
     ;; the command stream, in WRITEBACK memory: cleaned before the GPU reads it
     (define-buffer ,host cmds :memory :host-wb :writer :cpu :ring 1)
     (define-buffer ,host guest :memory :system :writer :cpu :ring 1)
     (define-buffer ,host tex :memory :host-wc :writer :cpu :ring 1)
     ;; a texture decoded into GPU memory on every draw, or reused when its source's hash was decoded before
     (define-buffer-copy ,host tex-up :from guest :to tex :bytes (65536 16777216)
       :options ((:decode :engine :cpu-copy
                          :terms (((:cpu :read :src) :bytes 1) ((:cpu :decode) :bytes 1) ((:cpu :write :dst) :bytes 1)))
                 (:reuse :engine :cpu-copy :reuse-of :decode :hit ,hit
                         :check (((:cpu :read :src) :bytes 1) ((:cpu :hash) :bytes 1))))
       :today :decode)))
;; the sync words: write-combined memory is illegal for them (a CPU read, no shadow of what the GPU writes); in
;; WRITEBACK memory with an invalidate first. The vertices: a rate decides, today's write-combined memory stays
(declare-a8 :a8)
(bufplan-reads-table :a8 'sync)
(bufplan-reads-table :a8 'verts)
(format t "a8: sync ~A, invalidate ~S, clean verts ~S, clean cmds ~S~%"
        (bufplan-memory-case (:a8 sync) (:host-wc "wc") (:host-wb "writeback"))
        (bufplan-buffer-obliged (:a8 sync) :inv-before-cpu-read) (bufplan-buffer-obliged (:a8 verts) :clean-before-gpu-read)
        (bufplan-buffer-obliged (:a8 cmds) :clean-before-gpu-read))
;; textures, no content ever seen twice (hit 0): decoding stays, the reuse dominated (its check costs, saves nothing)
(bufplan-copy-table :a8 'tex-up)
;; nine draws in ten reuse a texture: a rate decides without them; measured (the test's numbers): reuse
(declare-a8 :a8 :hit 90)
(bufplan-copy-table :a8 'tex-up)
(declare-a8 :a8 :hit 90
  :rates (((:cpu :read :host-wb) 100000) ((:cpu :write :host-wc) 60000) ((:cpu :write :host-wb) 100000)
          ((:gpu :read :host-wc) 40000) ((:gpu :read :host-wb) 50000) ((:gpu :write :host-wb) 50000)
          ((:gpu :write :host-wc) 40000) ((:cpu :read :system) 100000) ((:cpu :decode) 2000000)
          ((:cpu :hash) 300000)))
(bufplan-copy-table :a8 'tex-up)
(bufplan-reads-table :a8 'verts)
(format t "a8 measured: verts ~A, clean ~S~%"
        (bufplan-memory-case (:a8 verts) (:host-wc "wc") (:host-wb "writeback"))
        (bufplan-buffer-obliged (:a8 verts) :clean-before-gpu-read))

;;;; ---- Passes: barriers by hazard, digests made stale by what a pass writes; residency (PR 10) --------------------
;;;; amdgpu's launches by kind: the rect copy of uploaded rows into the GS's memory, a batch of draws, the picture,
;;;; a readback, and the CPU's hash of the picture. Today every dispatch is followed by the strongest barrier (a
;;;; partial flush and a cache invalidate), and every dispatch clears the digests of all the GS's memory. The
;;;; host's 14 buffers are named on every submission's list.

(define-buffer-host :am-passes
  :memories ((:host-cached :where :host :cpu :cached :gpu :remote) (:device :where :device :cpu :none :gpu :local)
             (:system :where :host :cpu :cached :gpu :none)
             (:userptr :where :host :cpu :cached :gpu :remote :from :system :align 4096))
  :rates (((:submit :handle) nil))
  :barrier-today :visible
  :always-valid nil
  :submits 8
  :in-flight 3)
(define-buffer :am-passes upload :memory :host-cached :writer :cpu :ring 3)
(define-buffer :am-passes mem :memory :device :writer :gpu :ring 1)
(define-buffer :am-passes out :memory :host-cached :writer :gpu :ring 3 :exported t)
(define-buffer :am-passes readback :memory :host-cached :writer :gpu :ring 1)
(define-buffer :am-passes ib :memory :host-cached :writer :cpu :ring 3)
(define-buffer :am-passes gsm-mem :memory :userptr :writer :cpu :ring 1)
(define-buffer-pass :am-passes rect-copy :reads (upload) :writes ((mem :region)))
(define-buffer-pass :am-passes draws :reads (mem upload) :writes ((mem :region)))
(define-buffer-pass :am-passes picture :reads (mem) :writes ((out :region)))
(define-buffer-pass :am-passes pull :reads (mem) :writes (readback))
(define-buffer-pass :am-passes hash :agent :cpu :reads (out))
;; the barrier each pair needs: none where they share no buffer, a wait where the later only writes what the
;; earlier reads, visibility where it reads or writes what the earlier wrote, a write-back for the CPU
(bufplan-barrier-table :am-passes)
(format t "barriers: rect-copy then draws ~S, picture then draws ~S, picture then pull ~S, picture then hash ~S~%"
        (bufplan-barrier (:am-passes rect-copy draws)) (bufplan-barrier (:am-passes picture draws))
        (bufplan-barrier (:am-passes picture pull)) (bufplan-barrier (:am-passes picture hash)))
;; the digests of the GS's memory: stale only where a pass writes it, and only in the region it names
(dolist (p '(rect-copy draws picture pull hash))
  (format t "~(~A~) makes stale of mem: ~(~A~), of out: ~(~A~)~%" p
          (bufplan-invalidates-key :am-passes p 'mem) (bufplan-invalidates-key :am-passes p 'out)))
;; residency: the always-valid mapping not written: every buffer on every list
(bufplan-residency-table :am-passes)
;; written: off the list, except the picture (exported to the window) and the GS's memory (imported)
(define-buffer-host :am-passes
  :memories ((:host-cached :where :host :cpu :cached :gpu :remote) (:device :where :device :cpu :none :gpu :local)
             (:system :where :host :cpu :cached :gpu :none)
             (:userptr :where :host :cpu :cached :gpu :remote :from :system :align 4096))
  :rates (((:submit :handle) 150000000))
  :barrier-today :visible
  :always-valid t
  :submits 8
  :in-flight 3)
(define-buffer :am-passes upload :memory :host-cached :writer :cpu :ring 3)
(define-buffer :am-passes mem :memory :device :writer :gpu :ring 1)
(define-buffer :am-passes out :memory :host-cached :writer :gpu :ring 3 :exported t)
(define-buffer :am-passes readback :memory :host-cached :writer :gpu :ring 1)
(define-buffer :am-passes ib :memory :host-cached :writer :cpu :ring 3)
(define-buffer :am-passes gsm-mem :memory :userptr :writer :cpu :ring 1)
(bufplan-residency-table :am-passes)
(format t "always valid: mem ~S, out ~S, gsm-mem ~S~%" (bufplan-always-valid (:am-passes mem))
        (bufplan-always-valid (:am-passes out)) (bufplan-always-valid (:am-passes gsm-mem)))
