;;;; gpuvk_int64_refusal.lisp - gpuvk-prog.lisp refuses shaders needing shaderInt64/imageCubeArray before present-vk-module.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :dev.gpu.nvgpu)

(defparameter *test-device-int64* 1)
(defparameter *test-device-cube-arr* 1)
(defparameter *test-vk-mod-calls* 0)

(setf (symbol-function 'present:host-vkp-shader-int64) (lambda () *test-device-int64*))
(setf (symbol-function 'present:host-vkp-image-cube-array) (lambda () *test-device-cube-arr*))
(setf (symbol-function 'present:present-vk-module)
      (lambda (dev words n)
        (declare (ignore dev words n))
        (setq *test-vk-mod-calls* (+ *test-vk-mod-calls* 1))
        (+ #x1000 *test-vk-mod-calls*)))

(let ((p (present::make-present))
      (fs (gfx-code shade-stage fragment)))
  ;; 1. Device with shaderInt64: graphics & compute shaders with 64-bit integers are handed to present-vk-module
  (setq *test-device-int64* 1 *test-device-cube-arr* 1
        isel::*test-spv-int64* 1 isel::*test-spv-cube-arr* 0)
  (let* ((i1 (mx-vk-translate p fs 0 #x10000 0))
         (i2 (mx-vk-comp-translate p #x20000 1 1 1 0)))
    (format t "int64=1 mod=1: gfx-ok=~D comp-ok=~D calls=~D refused=~D~%"
            (if (/= (present:progs-handle i1) 0) 1 0)
            (if (/= (present:progs-handle i2) 0) 1 0)
            *test-vk-mod-calls* present::*vkgfx-int64-refused*))

  ;; 2. Device without shaderInt64, shader without 64-bit integers: handed to present-vk-module
  (setq *test-device-int64* 0 isel::*test-spv-int64* 0)
  (let* ((i1 (mx-vk-translate p fs 0 #x11000 0))
         (i2 (mx-vk-comp-translate p #x21000 1 1 1 0)))
    (format t "int64=0 mod=0: gfx-ok=~D comp-ok=~D calls=~D refused=~D~%"
            (if (/= (present:progs-handle i1) 0) 1 0)
            (if (/= (present:progs-handle i2) 0) 1 0)
            *test-vk-mod-calls* present::*vkgfx-int64-refused*))

  ;; 3. Device without shaderInt64, shader WITH 64-bit integers: refused before present-vk-module, said once, counted
  (setq *test-device-int64* 0 isel::*test-spv-int64* 1)
  (let* ((i1 (mx-vk-translate p fs 0 #x12000 0))
         (w1 (isel::mxspv-why isa.nvsass::*mx-xl*))
         (i2 (mx-vk-translate p fs 0 #x13000 0))
         (w2 (isel::mxspv-why isa.nvsass::*mx-xl*))
         (i3 (mx-vk-comp-translate p #x22000 1 1 1 0))
         (w3 (isel::mxspv-why isa.nvsass::*mx-xl*)))
    (format t "int64=0 mod=1: h=(~D ~D ~D) why=(~D ~D ~D) calls=~D refused=~D~%"
            (present:progs-handle i1) (present:progs-handle i2) (present:progs-handle i3)
            w1 w2 w3 *test-vk-mod-calls* present::*vkgfx-int64-refused*))

  ;; 4. Device without imageCubeArray, shader WITH SampledCubeArray: refused via present-vkgfx-takes (not quad why 253)
  (setq *test-device-int64* 1 *test-device-cube-arr* 0
        isel::*test-spv-int64* 0 isel::*test-spv-cube-arr* 1)
  (let* ((i1 (mx-vk-translate p fs 0 #x14000 0))
         (w1 (isel::mxspv-why isa.nvsass::*mx-xl*))
         (i2 (mx-vk-comp-translate p #x24000 1 1 1 0))
         (w2 (isel::mxspv-why isa.nvsass::*mx-xl*)))
    (format t "cube=0 mod=1: h=(~D ~D) why=(~D ~D) calls=~D refused=~D~%"
            (present:progs-handle i1) (present:progs-handle i2)
            w1 w2 *test-vk-mod-calls* present::*vkgfx-cube-arr-refused*))

  ;; 5. Host compute limits (#4481): mx-vk-comp-limits-ok-p respects vk-limit-rt bounds
  (let ((max-lds-dw (wrap 32 (min 12288 (ash (isa.vk:vk-limit-rt isa.vk::max-compute-shared-memory-size) -2))))
        (max-thr (wrap 32 (min 1024 (isa.vk:vk-limit-rt isa.vk::max-compute-work-group-invocations)))))
    (format t "vk-comp-limits: zero=~D min=~D lds-ok=~D lds-over=~D thr-over=~D~%"
            (mx-vk-comp-limits-ok-p 0 1 1 0)
            (mx-vk-comp-limits-ok-p 1 1 1 0)
            (mx-vk-comp-limits-ok-p 1 1 1 max-lds-dw)
            (mx-vk-comp-limits-ok-p 1 1 1 (+ max-lds-dw 1))
            (mx-vk-comp-limits-ok-p (+ max-thr 1) 1 1 0))))
