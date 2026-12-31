;;;; nvrmframe.lisp - what Linux gives the raw NVIDIA presenter, nvframe.lisp (XSPE_GPU=nvrm).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Supported Switch (nvgpu) 3D clears and draws run natively on the card's 3D class (nv3d.lisp); unsupported draws
;;;; sync back and fall back to the CPU rasterizer (swraster.lisp; nvsw.lisp). PRESENT-NV-CLEAR and PRESENT-NV-DRAW stay
;;;; for the tests.

(in-package :gpucard)
(define-cards (0 :hostisa.nvrm))

(in-package :present)

(defmacro nv-label () "nvrm")
(defconstant +nv-kinds+ (logior +work-compute+ +work-3d+))
;; the workspace, block 1: the channel's own words end at #x3000, and #x40000 asked for make one of #x43000
(defconstant +nv-workspace-bytes+ #x40000)
(defconstant +nv-kern-off+ #x3400 "a caller's kernel (3 KiB)")
(defconstant +nv-cb0-off+ #x4000 "constant buffer 0 (1 KiB)")
(defconstant +nv-qring-off+ #x8000 "the ring of 16 batches (16 KiB)")
(defconstant +nv-staging-bytes+ 0 "no block of its own: the workspace's end")
(defconstant +nv-buf-off+ #xC000)
(defconstant +nv-buf-cap+ #x34000 "208 KiB")
;; the presenter's own kernels: a block of their own. In its first 64 KiB, so that none crosses a 4 GiB boundary: Pascal's
;; QMD gives 32 bits of the address, SET_PROGRAM_REGION the rest
(defconstant +nv-heap-bytes+ #x10000)
(defconstant +nv-fill-off+ 0)
(defconstant +nv-blit-off+ #x1000)
(defconstant +nv-tri-off+ #x2000)

(defun nv3d-mem-write32 (handle off val)
  (declare (type u64 handle off) (type u32 val))
  (hostisa.nvrm:host-nvrm-map-write32 (wrap 32 handle) off val) nil)
(defun nv3d-mem-read32 (handle off)
  (declare (type u64 handle off))
  (hostisa.nvrm:host-nvrm-map-read32 (wrap 32 handle) off))
(defun nv3d-mem-fence () (hostisa.nvrm:host-nvrm-fence) nil)
(defun nv3d-host-ws-handle () (wrap 64 (hostisa.nvrm::block-map gpucard::*card-0* 1)))

(defun nv-3d-reset () (nv3d-surf-reset-all) (nv3d-batch-reset) nil)
(defun nv-3d-flush () (nv3d-batch-flush-live) nil)
(defun nv-3d-before-compute () (nv3d-interop-before-compute) nil)
(defun nv-3d-after-compute () (nv3d-interop-after-compute 0) nil)
(defun nv-draws-status () (present-nv-sw-status) (nv3d-surf-status) (nv3d-batch-status) (nv3d-refusal-status) nil)
