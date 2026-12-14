;;;; present.lisp - evaluated tests for XSPE_GPU=d3dkmt_nv presenter (clear, masked clear, compute).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(hostisa.d3dkmt.nv:d3dkmt-nv-ref-enable)

(let ((ok 1)
      (g (make-gfx)))
  (flet ((chk (name got exp)
           (unless (eql got exp)
             (setq ok 0)
             (format t "FAIL ~A: got ~S expected ~S~%" name got exp))))
    (chk "open" (present-open 64 64 2) 0)
    (chk "nv-gpu" (present-nv-gpu) 1)
    ;; Pack colour and mask derived from core:*texfmts* (#x13000 = a8b8g8r8, big-endian)
    (let ((pcol (present-nv-pack-color #x13000 (f32-bits 1.0) (f32-bits 0.5) (f32-bits 0.25) (f32-bits 1.0)))
          (pmask (present-nv-pack-mask #x13000 #x5)))
      (chk "pack-a8b8g8r8" pcol #xFF8040FF)
      (chk "mask-rb" pmask #xFF00FF00))
    ;; Direct GPU buffer 2D fill + masked RMW via SM89 fill-kernel on :nv ref
    (let ((bgpu (present-nv-buf-gpu))
          (bcpu (present-nv-buf-cpu)))
      (chk "fill-full" (present-nv-fill-gpu bgpu 4 2 4 #xAABBCCDD #xFFFFFFFF) 1)
      (chk "fill-masked" (present-nv-fill-gpu bgpu 2 1 4 #x00110022 #x00FF00FF) 1)
      (chk "gpu-00" (host-d3dkmt-read-u32 bcpu) #xAA11CC22)
      (chk "gpu-02" (host-d3dkmt-read-u32 (+ bcpu 8)) #xAABBCCDD)
      (chk "gpu-10" (host-d3dkmt-read-u32 (+ bcpu 16)) #xAABBCCDD))
    ;; Guest RAM colour clear + partial channel mask clear via core:gfx -> GPU fill -> mem-write
    (dotimes (i 32)
      (mem-write 32 (+ #x20000 (* i 4)) #x11223344 :le))
    (setf (gfx-ref g pass width) 8
          (gfx-ref g pass height) 4
          (gfx-ref g attachment 0 address) #x20000
          (gfx-ref g attachment 0 pitch) 32
          (gfx-ref g attachment 0 layout) 0
          (gfx-ref g color-target 0 format) #x13000)
    ;; Full clear on 4x2 rect at (0,0) with (1.0, 0.5, 0.25, 1.0) -> LE 0xFF8040FF
    (gfx-clear g 1 0 1.0 0.5 0.25 1.0 1.0 0 0 0 4 2)
    (present-clear *present* g)
    ;; Masked clear (write-mask #x5 = R|B) on 2x1 rect at (0,0) with (0.0, 1.0, 0.0, 1.0) -> R=00, B=00 -> LE 0xFF800000
    (gfx-clear-masked g 1 0 #x5 0.0 1.0 0.0 1.0 1.0 0 0 0 2 1)
    (present-clear *present* g)
    (chk "guest-00-masked" (mem-read 32 #x20000 :le) #x008000FF)
    (chk "guest-00-masked-be" (mem-read 32 #x20000 :be) #xFF008000)
    (chk "guest-02-full" (mem-read 32 #x20008 :le) #xFF8040FF)
    (chk "guest-05-oob" (mem-read 32 #x20014 :le) #x11223344)
    (chk "guest-13-full" (mem-read 32 (+ #x20000 (* (+ 8 3) 4)) :le) #xFF8040FF)
    ;; Unsupported depth clear falls back and increments fallback counter
    (gfx-clear g 2 0 0.0 0.0 0.0 0.0 1.0 0 0 0 4 2)
    (present-clear *present* g)
    (chk "clears-gpu" *d3dkmt-nv-gpu-clears* 2)
    (chk "clears-fb" *d3dkmt-nv-fallback-clears* 1)
    ;; Direct SM89 user kernel dispatch via present-nv-compute
    (host-d3dkmt-arg-clear)
    (let ((kb (d3dkmt-nv-sm89-build-add-tid-kernel 0))
          (out-cpu (+ (present-nv-buf-cpu) #x1000))
          (out-gpu (+ (present-nv-buf-gpu) #x1000)))
      (host-d3dkmt-write-mem (present-nv-kern-cpu) 0 kb)
      (host-d3dkmt-arg-clear)
      (host-d3dkmt-arg-set64 0 out-gpu)
      (host-d3dkmt-arg-set32 8 #x3000)
      (host-d3dkmt-arg-set32 12 #x0040)
      (host-d3dkmt-write-mem (present-nv-cb0-cpu) 0 256)
      (chk "compute" (present-nv-compute 1 1 1 8 1 1 256 16 0) 1)
      (chk "compute-0" (host-d3dkmt-read-u32 out-cpu) #x3040)
      (chk "compute-7" (host-d3dkmt-read-u32 (+ out-cpu (* 7 4))) #x3047))
    ;; Picture / show path
    (chk "pic" (present-picture 4 4) 1)
    (present-picture-put 0 #x12345678)
    (present-show)
    (present-close)
    (chk "closed" (present-nv-gpu) 0)
    (format t "d3dkmt_nv_present: ~A~%" (if (= ok 1) "PASS" "FAIL"))))
