;;;; d3dkmtframe.lisp - what Windows gives the raw NVIDIA presenter, nvframe.lisp (XSPE_GPU=d3dkmt_nv).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A machine's 3D clears and draws are not run by the card here: the CPU draws them (swraster.lisp; nvsw.lisp says
;;;; why). PRESENT-NV-CLEAR and PRESENT-NV-DRAW stay for the tests and for the card's own rasterizer to come.

(in-package :gpucard)
(define-cards (0 :hostisa.d3dkmt.nv))

(in-package :present)

(defmacro nv-label () "d3dkmt_nv")
;; Compute-only on Windows WDDM: the documented #x0C84 NVDA/NV** channel descriptor does not
;; allocate the 3D class (#xC997/#xC797) on subchannel 0, so present-sw-gpu-* stays safely off
;; until a WDDM 3D class-allocation path is documented.
(defconstant +nv-kinds+ +work-compute+)
;; the workspace, block 1: 64 KiB asked for make one of 128 KiB
(defconstant +nv-workspace-bytes+ #x10000)
(defconstant +nv-kern-off+ #x0400 "a caller's kernel (3 KiB)")
(defconstant +nv-cb0-off+ #x1000 "constant buffer 0 (512 bytes)")
(defconstant +nv-qring-off+ #x6000 "the ring of 16 batches (16 KiB)")
;; UNVERIFIED: a lock of an allocation over 64 KiB gives 64 KiB alone, so no block is larger
(defconstant +nv-staging-bytes+ #x10000)
(defconstant +nv-buf-off+ #xA000 "in the workspace, when the staging buffer has no block of its own")
(defconstant +nv-buf-cap+ #x6000 "24 KiB")
;; the presenter's own kernels lie in the workspace
(defconstant +nv-heap-bytes+ 0)
(defconstant +nv-fill-off+ 0)
(defconstant +nv-blit-off+ #x4000 "2 KiB")
(defconstant +nv-tri-off+ #x4800 "6 KiB")

(defun nv3d-mem-write32 (handle off val)
  (declare (type u64 handle off) (type u32 val))
  (hostisa.d3dkmt:host-d3dkmt-write-u32 (+ handle off) val) nil)
(defun nv3d-mem-read32 (handle off)
  (declare (type u64 handle off))
  (hostisa.d3dkmt:host-d3dkmt-read-u32 (+ handle off)))
(defun nv3d-mem-fence () nil)
(defun nv3d-host-ws-handle () (hostisa.d3dkmt.nv::block-place gpucard::*card-0* 1))

(defun nv-3d-reset () (nv3d-surf-reset-all) (nv3d-batch-reset) nil)
(defun nv-3d-flush () (nv3d-batch-flush-live) nil)
(defun nv-3d-before-compute () (nv3d-interop-before-compute) nil)
(defun nv-3d-after-compute () (nv3d-interop-after-compute 0) nil)
(defun nv-draws-status () (present-nv-sw-status) (nv3d-surf-status) (nv3d-batch-status) (nv3d-refusal-status) nil)
