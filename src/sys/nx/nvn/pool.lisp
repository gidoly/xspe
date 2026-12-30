;;;; pool.lisp - the rest of NVNmemoryPoolBuilder, NVNmemoryPool, NVNbufferBuilder and NVNbuffer.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/gpu/nvn/nvn_object.c ([SCARLETNX]).
;;;;
;;;; The getters read what mem.lisp's setters keep. The CPU and the GPU
;;;; share guest memory here, and the GPU's writes land there before the
;;;; CPU reads them: a pool's or a buffer's mapped range has nothing to
;;;; flush or to drop. A virtual pool (flags #x200, no storage) reserves
;;;; its GPU range at Initialize; MapVirtual maps the pages of other pools'
;;;; storage into that range, or unmaps them, in Maxwell's GMMU.

(in-package :sys.nx.nvn)

;; NVNmappingRequest, 40 bytes: the physical pool, its offset, the virtual pool's offset, the size, the storage class
(defconstant +mapreq-physical+ 0)
(defconstant +mapreq-physical-offset+ 8)
(defconstant +mapreq-virtual-offset+ 16)
(defconstant +mapreq-size+ 24)
(defconstant +mapreq-bytes+ 40)

(defun nvn-memory-pool-map-virtual (p n requests)
  "apply the N mapping requests at REQUESTS to virtual pool P, in order: each maps SIZE bytes of a physical pool's
   storage from its offset at the virtual pool's offset, or unmaps them (no physical pool). A request past the pool,
   or of a pool with no storage, stops the list (the requests before it stay) and gives 0 (said once); else 1"
  (declare (type (unsigned-byte 64) p requests) (type (signed-byte 32) n))
  (let ((gpu (nr64 (+ p +mp-gpu+)))
        (psize (nr64 (+ p +mp-size+)))
        (ok 1))
    (declare (type (unsigned-byte 64) gpu psize) (type (unsigned-byte 32) ok))
    (dotimes (i (max n 0))
      (when (= ok 1)
        (let* ((r (+ requests (* i +mapreq-bytes+)))
               (physical (nr64 (+ r +mapreq-physical+)))
               (voff (nr64 (+ r +mapreq-virtual-offset+)))
               (size (nr64 (+ r +mapreq-size+)))
               (phys (if (= physical 0) 0 (nr64 (+ physical +mp-memory+)))))
          (declare (type (unsigned-byte 64) r physical voff size phys))
          (cond ((or (logbitp 63 voff) (> voff psize) (> size (- psize voff)))
                 (when (nvn-say-once 27)
                   (say 0 "nvn: a virtual pool's mapping request at " (hex voff 8) " of " (hex size 8)
                        " bytes, past its " (hex psize 8) " (the first; the others are not said)"))
                 (setq ok 0))
                ((= physical 0)
                 (let ((dst-va (wrap 64 (+ gpu voff))))
                   (declare (type (unsigned-byte 64) dst-va))
                   (nv-gpu-wait-idle)
                   (mx-gpu-resident-remove dst-va size)
                   (mx-pool-range-remove dst-va size)
                   (gmmu-unmap dst-va size 0 0)))
                ((= phys 0)
                 (when (nvn-say-once 28)
                   (say 0 "nvn: a virtual pool's mapping request of a pool with no storage (the first; the others"
                        " are not said)"))
                 (setq ok 0))
                (t
                 (let ((dst-va (wrap 64 (+ gpu voff))))
                   (declare (type (unsigned-byte 64) dst-va))
                   (nv-gpu-wait-idle)
                   (gmmu-map dst-va (wrap 64 (+ phys (nr64 (+ r +mapreq-physical-offset+)))) size
                             +gmmu-kind-pitch+)
                   (mx-pool-range-add dst-va size)
                   (if (nvn-pool-flags-gpu-resident-p (nr32 (+ physical +mp-flags+)))
                       (mx-gpu-resident-add dst-va size)
                       (mx-gpu-resident-remove dst-va size))))))))
    ok))

;;; ---- the hooks ---------------------------------------------------------------------------------------------

(defhook nvn-memory-pool-builder-get-device "nvnMemoryPoolBuilderGetDevice"
  :family memory-pool :ret :addr :args ((b :addr))
  (nr64 (+ b +mpb-device+)))
(defhook nvn-memory-pool-builder-get-memory "nvnMemoryPoolBuilderGetMemory"
  :family memory-pool :ret :addr :args ((b :addr)) :nvn-ret nvn-void* :nvn-args (nvn-const-nvnmemorypoolbuilder*)
  (nr64 (+ b +mpb-memory+)))
(defhook nvn-memory-pool-builder-get-size "nvnMemoryPoolBuilderGetSize"
  :family memory-pool :ret :usize :args ((b :addr)) :nvn-ret nvn-size_t :nvn-args (nvn-const-nvnmemorypoolbuilder*)
  (nr64 (+ b +mpb-size+)))
(defhook nvn-memory-pool-builder-get-flags "nvnMemoryPoolBuilderGetFlags"
  :family memory-pool :ret :i32 :args ((b :addr)) :nvn-ret nvn-nvnmemorypoolflags :nvn-args (nvn-const-nvnmemorypoolbuilder*)
  (nr32 (+ b +mpb-flags+)))
;; a pool over an NvRm native image (the SDK's nvnNativeImageInitialize): the storage is none, as the driver
;; clears it (SetStorage clears the handle)
(defhook nvn-memory-pool-builder-set-native-handle-nvx "nvnMemoryPoolBuilderSetNativeHandleNVX"
  :family memory-pool :ret :void :args ((b :addr) (handle :i32))
  (nw64 (+ b +mpb-memory+) 0) (nw64 (+ b +mpb-size+) 0) (nw32 (+ b +mpb-native+) (wrap 32 handle)) 0)
(defun nvn-pool-sync-range (p offset size write-p)
  "notify GPU caches of a CPU flush (WRITE-P = t) or read (WRITE-P = nil) over [OFFSET, OFFSET+SIZE) of pool P"
  (declare (type (unsigned-byte 64) p size) (type (signed-byte 64) offset))
  (when (and (/= p 0) (> size 0) (= (nr32 (+ p +mp-magic+)) +nvn-magic-pol+))
    (let ((gpu (nr64 (+ p +mp-gpu+)))
          (psize (nr64 (+ p +mp-size+))))
      (declare (type (unsigned-byte 64) gpu psize))
      (when (and (/= gpu 0) (>= offset 0) (< offset psize))
        (let* ((off (the (unsigned-byte 64) offset))
               (bytes (min size (- psize off))))
          (declare (type (unsigned-byte 64) off bytes))
          (when (> bytes 0)
            (nv-gpu-wait-idle)
            (if write-p
                (mx-wrote (+ gpu off) bytes)
                (mx-before-read (+ gpu off) bytes)))))))
  0)

(defhook nvn-memory-pool-flush-mapped-range "nvnMemoryPoolFlushMappedRange"
  :family memory-pool :ret :void :args ((p :addr) (offset :isize) (size :usize)) :nvn-ret nvn-void :nvn-args (nvn-const-nvnmemorypool* nvn-ptrdiff_t nvn-size_t)
  (nvn-pool-sync-range p offset size t))
(defhook nvn-memory-pool-invalidate-mapped-range "nvnMemoryPoolInvalidateMappedRange"
  :family memory-pool :ret :void :args ((p :addr) (offset :isize) (size :usize)) :nvn-ret nvn-void :nvn-args (nvn-const-nvnmemorypool* nvn-ptrdiff_t nvn-size_t)
  (nvn-pool-sync-range p offset size nil))
(defhook nvn-memory-pool-map-virtual "nvnMemoryPoolMapVirtual"
  :family memory-pool :ret :bool :args ((p :addr) (n :i32) (requests :addr)) :nvn-ret nvn-nvnboolean :nvn-args (nvn-nvnmemorypool* nvn-int nvn-const-nvnmappingrequest*)
  (nvn-memory-pool-map-virtual p n requests))

(defhook nvn-buffer-builder-get-device "nvnBufferBuilderGetDevice"
  :family buffer :ret :addr :args ((b :addr))
  (nr64 (+ b +bufb-device+)))
(defhook nvn-buffer-builder-get-memory-pool "nvnBufferBuilderGetMemoryPool"
  :family buffer :ret :addr :args ((b :addr)) :nvn-ret nvn-nvnmemorypool* :nvn-args (nvn-const-nvnbufferbuilder*)
  (nr64 (+ b +bufb-pool+)))
(defhook nvn-buffer-builder-get-memory-offset "nvnBufferBuilderGetMemoryOffset"
  :family buffer :ret :isize :args ((b :addr)) :nvn-ret nvn-ptrdiff_t :nvn-args (nvn-const-nvnbufferbuilder*)
  (nr64 (+ b +bufb-offset+)))
(defhook nvn-buffer-builder-get-size "nvnBufferBuilderGetSize"
  :family buffer :ret :usize :args ((b :addr)) :nvn-ret nvn-size_t :nvn-args (nvn-const-nvnbufferbuilder*)
  (nr64 (+ b +bufb-size+)))
(defhook nvn-buffer-get-memory-pool "nvnBufferGetMemoryPool"
  :family buffer :ret :addr :args ((buf :addr)) :nvn-ret nvn-nvnmemorypool* :nvn-args (nvn-const-nvnbuffer*)
  (nr64 (+ buf +buf-pool+)))
(defhook nvn-buffer-get-memory-offset "nvnBufferGetMemoryOffset"
  :family buffer :ret :isize :args ((buf :addr)) :nvn-ret nvn-ptrdiff_t :nvn-args (nvn-const-nvnbuffer*)
  (nr64 (+ buf +buf-offset+)))
(defun nvn-buffer-sync-range (buf offset size write-p)
  "notify GPU caches of a CPU flush (WRITE-P = t) or read (WRITE-P = nil) over [OFFSET, OFFSET+SIZE) of buffer BUF"
  (declare (type (unsigned-byte 64) buf size) (type (signed-byte 64) offset))
  (when (and (/= buf 0) (> size 0) (>= offset 0) (= (nr32 (+ buf +buf-magic+)) +nvn-magic-buf+))
    (let ((off64 (the (unsigned-byte 64) offset))
          (bsz (nr64 (+ buf +buf-size+)))
          (pool (nr64 (+ buf +buf-pool+)))
          (poff (nr64 (+ buf +buf-offset+))))
      (declare (type (unsigned-byte 64) off64 bsz pool poff))
      (when (and (< off64 bsz) (<= poff (- #x7FFFFFFFFFFFFFFF off64)))
        (let ((span (min size (- bsz off64))))
          (declare (type (unsigned-byte 64) span))
          (nvn-pool-sync-range pool (the (signed-byte 64) (+ poff off64)) span write-p)))))
  0)

(defhook nvn-buffer-flush-mapped-range "nvnBufferFlushMappedRange"
  :family buffer :ret :void :args ((buf :addr) (offset :isize) (size :usize)) :nvn-ret nvn-void :nvn-args (nvn-const-nvnbuffer* nvn-ptrdiff_t nvn-size_t)
  (nvn-buffer-sync-range buf offset size t))
(defhook nvn-buffer-invalidate-mapped-range "nvnBufferInvalidateMappedRange"
  :family buffer :ret :void :args ((buf :addr) (offset :isize) (size :usize)) :nvn-ret nvn-void :nvn-args (nvn-const-nvnbuffer* nvn-ptrdiff_t nvn-size_t)
  (nvn-buffer-sync-range buf offset size nil))

(lock-allow machine :gpu-wait nvn-pool-sync-range :issue 5169)
