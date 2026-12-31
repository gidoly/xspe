;;;; nvmem.lisp - nvdrv's memory devices: nvmap's handles to guest memory, nvhost-as-gpu's GPU address space.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; Ported from ScarletNX's src/nx/hle/services/nvdrv.c, nvdrv.h,
;;;; nvdrv_ioctl.h, nvdrv_nvmap.h and nvdrv_as_gpu.h ([SCARLETNX]), which are
;;;; ported from Eden (src/core/hle/service/nvdrv/devices/nvmap.cpp,
;;;; nvhost_as_gpu.cpp, nvhost_ctrl.cpp, nvhost_ctrl_gpu.cpp, nvhost_gpu.cpp,
;;;; src/core/hle/service/nvdrv/core/syncpoint_manager.h,
;;;; src/video_core/memory_manager.h):
;;;; SPDX-FileCopyrightText: Copyright 2026 Eden Emulator Project
;;;; SPDX-FileCopyrightText: Copyright 2018 yuzu Emulator Project
;;;; SPDX-FileCopyrightText: 2021 yuzu Emulator Project
;;;; SPDX-FileCopyrightText: 2021 Skyline Team and Contributors
;;;; SPDX-FileCopyrightText: 2022 yuzu Emulator Project
;;;; SPDX-FileCopyrightText: 2022 Skyline Team and Contributors
;;;; (Eden's code is GPL-2.0-or-later.)
;;;;
;;;; An ioctl's argument goes through a scratch buffer of 16 KiB (*NV-D*):
;;;; the guest's input copied in, the device's handler reads and writes it,
;;;; and it is copied to the guest's output (nvdrv.lisp). The words are
;;;; little-endian, by byte offset in the device's argument.
;;;;
;;;;   * /dev/nvmap: handles 1 to 8191 to guest memory. CREATE gives the
;;;;     next number never used, then the freed numbers in the order they
;;;;     were freed (the SDK's NvRm knows a freed number for a moment after
;;;;     FREE). FROM_ID takes another reference (the id is the number);
;;;;     ALLOC backs the handle with page-aligned guest memory; FREE gives a
;;;;     reference back and, with the last one and no GPU mapping of it,
;;;;     answers the memory and ends the handle; PARAM and GET_ID read it.
;;;;   * /dev/nvhost-as-gpu: the GPU's address space (src/dev/gpu/nvgpu/mmu.lisp)
;;;;     and its allocator, first fit in units of 64 KiB from 0x4_0000_0000
;;;;     (Eden's split) to the end of the 40 bits. ALLOC_SPACE and FREE_SPACE
;;;;     reserve and give back; MAP_BUFFER_EX maps a handle's memory (at the
;;;;     program's address, the allocator's, or as a remap of part of an
;;;;     earlier mapping; with handle 0 and REMAP, only the PTE kind
;;;;     changes); UNMAP_BUFFER ends a mapping's pieces; REMAP maps or unmaps
;;;;     in big pages; GET_VA_REGIONS and ALLOC_AS_EX tell and set the
;;;;     layout. Each piece of a mapping pins its handle: FREE of a mapped
;;;;     handle answers no memory, and the handle ends with its last piece.
;;;;
;;;; The GA10F's (the Switch 2's GPU model, src/dev/gpu/nvgpu/model/ga10f.lisp:
;;;; its feature :guest-va): a memory pool with storage has its storage's
;;;; CPU address as its GPU address ([SCARLETNX] docs/platforms/nx/ounce.md),
;;;; so the GPU addresses below the end of the guest's address space are
;;;; kept for the maps at such a fixed offset. The free ranges start at the
;;;; allocator's first unit, not at the split, and the allocator's own
;;;; addresses start past the end of the guest's space (ScarletNX's va_lo
;;;; and va_alloc_lo): a fixed ALLOC_SPACE or MAP_BUFFER_EX below it takes
;;;; its range, and FREE_SPACE gives it back.
;;;;
;;;; Not done: ScarletNX's FREE answers no memory either when the guest has
;;;; locked the range (svcSetMemoryAttribute); the kit has no memory
;;;; attributes yet.

(in-package :os.horizon.service)

;;; ---- the ioctl's argument --------------------------------------------------------------------------------------

(defconstant nv-scratch #x4000)
;; NvResult (nvdrv_ioctl.h, Switchbrew's "NV services")
(defconstant nv-ok 0)
(defconstant nv-not-implemented 1)
(defconstant nv-bad-parameter 4)
(defconstant nv-timeout 5)
(defconstant nv-insufficient-memory 6)
(defconstant nv-invalid-state 8)
(defconstant nv-file-operation-failed #x30003)
(defconstant nv-config-var-not-found #x30006)

(declaim (type (simple-array u8 (16384)) *nv-d*))
(defparameter *nv-d* (make-array 16384 :element-type 'u8 :initial-element 0))

(defun d8 (o) (declare (type u32 o)) (aref *nv-d* (logand o #x3FFF)))
(defun d32 (o)
  (declare (type u32 o))
  (logior (d8 o) (ash (d8 (+ o 1)) 8) (ash (d8 (+ o 2)) 16) (ash (d8 (+ o 3)) 24)))
(defun d64 (o) (declare (type u32 o)) (logior (d32 o) (ash (d32 (+ o 4)) 32)))
(defun sd8 (o v) (declare (type u32 o) (type u8 v)) (setf (aref *nv-d* (logand o #x3FFF)) v) nil)
(defun sd32 (o v)
  (declare (type u32 o v))
  (dotimes (i 4) (sd8 (+ o i) (ldb (byte 8 (* 8 i)) v)))
  nil)
(defun sd64 (o v) (declare (type u32 o) (type u64 v)) (sd32 o (ldb (byte 32 0) v)) (sd32 (+ o 4) (ldb (byte 32 32) v)))

;; an ioctl's number: the command in bits 7:0, its group in 15:8, its argument's size in 29:16, the direction in 31:30
(defconstant nv-ioc-nr-at 0)                       ; where each part of an ioctl's number lies
(defconstant nv-ioc-group-at 8)
(defconstant nv-ioc-size-at 16)
(defconstant nv-ioc-dir-at 30)
(defmacro nv-ioctl-cmd (c) `(ldb (byte 8 nv-ioc-nr-at) ,c))
(defmacro nv-ioctl-group (c) `(ldb (byte 8 nv-ioc-group-at) ,c))
(defmacro nv-ioctl-length (c) `(ldb (byte 14 nv-ioc-size-at) ,c))
(defmacro nv-ioctl-dir (c) `(ldb (byte 2 nv-ioc-dir-at) ,c))

;; nvmap's ioctls: its group, the numbers and the arguments of those a kit makes too
(defconstant nvmap-ioc-group 1)
(defconstant nvmap-ioc-create 1)
(defconstant nvmap-ioc-alloc 4)
(defconstant nvmap-ioc-get-id #xE)
(deflayout nvmap-create-args 8 (size 0) (handle 4))
(deflayout nvmap-alloc-args 32 (handle 0) (heap-mask 4) (flags 8) (align 12) (kind 16) (addr 24))
(deflayout nvmap-id-args 8 (id 0) (handle 4))

(declaim (type u32 *nv-said*))
(defparameter *nv-said* 0)
(defun nv-say-once (bit)
  "T the first time nvdrv's message BIT comes (32 of them)"
  (declare (type u8 bit))
  (if (logbitp bit *nv-said*) nil (progn (setq *nv-said* (logior *nv-said* (ash 1 bit))) t)))

;; the second output of Ioctl3: the bytes of the scratch buffer from *NV-X-OFF* on, *NV-X-LEN* of them (0: none)
(declaim (type u32 *nv-x-off* *nv-x-len*))
(defparameter *nv-x-off* 0)
(defparameter *nv-x-len* 0)
(declaim (type u64 *nv-sync-shim-cpu*))
(defparameter *nv-sync-shim-cpu* 0)

;;; ---- /dev/nvmap ------------------------------------------------------------------------------------------------

(defconstant nvmap-handles 8192)
(defconstant nvmap-default-alignment #x1000)
(defconstant nvmap-heap-allocated #x40000000)
(defconstant nvmap-alloc-uncached 2)
(defconstant nvmap-free-was-uncached 1)
(defconstant nv-as-size (ash 1 +aspace-bits+))  ; the guest's address space (ScarletNX's AS_SIZE)

(declaim (type (simple-array u32 (8192)) *nvh-size* *nvh-refs* *nvh-pins* *nvh-heap* *nvh-flags* *nvh-align* *nvh-free*)
         (type (simple-array u64 (8192)) *nvh-addr*)
         (type (simple-array u8 (8192)) *nvh-alive* *nvh-alloc* *nvh-kind*)
         (type u32 *nvh-next* *nvh-nfree*))
(defparameter *nvh-size* (make-array 8192 :element-type 'u32 :initial-element 0))
(defparameter *nvh-refs* (make-array 8192 :element-type 'u32 :initial-element 0))
(defparameter *nvh-pins* (make-array 8192 :element-type 'u32 :initial-element 0))
(defparameter *nvh-heap* (make-array 8192 :element-type 'u32 :initial-element 0))
(defparameter *nvh-flags* (make-array 8192 :element-type 'u32 :initial-element 0))
(defparameter *nvh-align* (make-array 8192 :element-type 'u32 :initial-element 0))
(defparameter *nvh-free* (make-array 8192 :element-type 'u32 :initial-element 0))
(defparameter *nvh-addr* (make-array 8192 :element-type 'u64 :initial-element 0))
(defparameter *nvh-alive* (make-array 8192 :element-type 'u8 :initial-element 0))
(defparameter *nvh-alloc* (make-array 8192 :element-type 'u8 :initial-element 0))
(defparameter *nvh-kind* (make-array 8192 :element-type 'u8 :initial-element 0))
(defparameter *nvh-next* 1)
(defparameter *nvh-nfree* 0)

(defun nvh-live-p (h) (declare (type u32 h)) (and (> h 0) (< h nvmap-handles) (= (aref *nvh-alive* h) 1)))

(defun nvh-cpu-addr (h offset)
  "the guest address of OFFSET in nvmap handle H -> its address, or 0 when not allocated or past the end"
  (declare (type u32 h offset))
  (if (and (nvh-live-p h) (= (aref *nvh-alloc* h) 1) (< offset (aref *nvh-size* h)))
      (wrap 64 (+ (aref *nvh-addr* h) offset))
      0))

(defun nvh-cpu-limit (h offset)
  "the bytes left from OFFSET to the end of nvmap handle H, or 0 when not allocated or past the end"
  (declare (type u32 h offset))
  (if (and (nvh-live-p h) (= (aref *nvh-alloc* h) 1) (< offset (aref *nvh-size* h)))
      (- (aref *nvh-size* h) offset)
      0))
(defun page-aligned-p (a) (declare (type u64 a)) (= (logand a #xFFF) 0))
(defun cpu-ok-p (cpu size)
  "guest memory a mapping points at: inside the guest's address space"
  (declare (type u64 cpu size))
  (and (<= size nv-as-size) (<= cpu (- nv-as-size size))))

(declaim (type u32 *nvmap-last-size*))
(defparameter *nvmap-last-size* 0)

(defun nvh-retire (h)
  "the last reference and pin gone: the number goes to the end of the free list"
  (declare (type u32 h))
  (h1x-iova-forget h)
  (setf (aref *nvh-alive* h) 0 (aref *nvh-alloc* h) 0 (aref *nvh-free* *nvh-nfree*) h)
  (setq *nvh-nfree* (+ *nvh-nfree* 1))
  nil)

(defun nvh-pin (h)
  (declare (type u32 h))
  (when (nvh-live-p h) (setf (aref *nvh-pins* h) (+ (aref *nvh-pins* h) 1)))
  nil)
(defun nvh-unpin (h)
  (declare (type u32 h))
  (when (and (nvh-live-p h) (> (aref *nvh-pins* h) 0))
    (setf (aref *nvh-pins* h) (- (aref *nvh-pins* h) 1))
    (when (and (= (aref *nvh-pins* h) 0) (= (aref *nvh-refs* h) 0)) (nvh-retire h)))
  nil)

(defun nvmap-create ()
  (let ((h 0))
    (declare (type u32 h))
    (cond ((< *nvh-next* nvmap-handles) (setq h *nvh-next* *nvh-next* (+ *nvh-next* 1)))
          ((> *nvh-nfree* 0)
           (setq h (aref *nvh-free* 0) *nvh-nfree* (- *nvh-nfree* 1))
           (dotimes (i *nvh-nfree*) (setf (aref *nvh-free* i) (aref *nvh-free* (+ i 1))))))
    (sd32 nvmap-create-args-handle-at h)
    (if (= h 0)
        (progn (when (nv-say-once 0) (say 0 "nvdrv: nvmap has no handle left (" (udec nvmap-handles) " in all)"))
               nv-insufficient-memory)
        (progn (setf (aref *nvh-size* h) (d32 nvmap-create-args-size-at) (aref *nvh-refs* h) 1 (aref *nvh-pins* h) 0 (aref *nvh-alive* h) 1
                     (aref *nvh-alloc* h) 0 (aref *nvh-heap* h) 0 (aref *nvh-flags* h) 0 (aref *nvh-align* h) 0
                     (aref *nvh-kind* h) 0 (aref *nvh-addr* h) 0)
               nv-ok))))

(defun nvmap-from-id ()
  (let ((h (d32 0)))
    (declare (type u32 h))
    (if (nvh-live-p h)
        (progn (setf (aref *nvh-refs* h) (+ (aref *nvh-refs* h) 1)) (sd32 4 h) nv-ok)
        nv-not-implemented)))

(defun nvmap-alloc ()
  (let ((h (d32 nvmap-alloc-args-handle-at)) (addr (d64 nvmap-alloc-args-addr-at)))
    (declare (type u32 h) (type u64 addr))
    (cond ((not (nvh-live-p h)) nv-not-implemented)
          ((or (= (aref *nvh-size* h) 0) (not (page-aligned-p addr)) (not (cpu-ok-p addr (aref *nvh-size* h))))
           nv-bad-parameter)
          (t (setf (aref *nvh-heap* h) (d32 nvmap-alloc-args-heap-mask-at)
                   (aref *nvh-flags* h) (d32 nvmap-alloc-args-flags-at)
                   (aref *nvh-align* h) (d32 nvmap-alloc-args-align-at)
                   (aref *nvh-kind* h) (d8 nvmap-alloc-args-kind-at) (aref *nvh-addr* h) addr (aref *nvh-alloc* h) 1)
             nv-ok))))

(defun nvmap-free ()
  (let ((h (d32 0)))
    (declare (type u32 h))
    (sd64 8 0) (sd32 16 0) (sd32 20 0)
    (if (not (nvh-live-p h))
        nv-not-implemented
        (progn
          (when (> (aref *nvh-refs* h) 0) (setf (aref *nvh-refs* h) (- (aref *nvh-refs* h) 1)))
          (when (and (= (aref *nvh-refs* h) 0) (= (aref *nvh-pins* h) 0))
            (sd64 8 (aref *nvh-addr* h))
            (sd32 16 (aref *nvh-size* h))
            (sd32 20 (if (= (logand (aref *nvh-flags* h) nvmap-alloc-uncached) 0) 0 nvmap-free-was-uncached))
            (nvh-retire h))
          nv-ok))))

(defun nvmap-param ()
  (let ((h (d32 0)) (v 0) (r nv-ok))
    (declare (type u32 h v r))
    (if (not (nvh-live-p h))
        (setq r nv-not-implemented)
        (case (d32 4)
          (1 (setq v (aref *nvh-size* h)))
          (2 (setq v (if (= (aref *nvh-align* h) 0) nvmap-default-alignment (aref *nvh-align* h))))
          (3 (setq v (ldb (byte 32 0) (aref *nvh-addr* h))))        ; as Ryujinx answers it (Eden: EINVAL)
          (4 (setq v (if (= (aref *nvh-alloc* h) 1) nvmap-heap-allocated 0)))
          (5 (setq v (aref *nvh-kind* h)))
          (6 (setq v 0))
          (otherwise (setq r nv-not-implemented))))
    (when (= r nv-ok) (sd32 8 v))
    r))

(defun nvmap-get-id ()
  (let ((h (d32 nvmap-id-args-handle-at)))
    (declare (type u32 h))
    (if (nvh-live-p h) (progn (sd32 nvmap-id-args-id-at h) nv-ok) nv-not-implemented)))

(defun ioctl-nvmap (cmd)
  (declare (type u32 cmd))
  (case (nv-ioctl-cmd cmd)
    (1 (nvmap-create))
    (3 (nvmap-from-id))
    (4 (nvmap-alloc))
    (5 (nvmap-free))
    (9 (nvmap-param))
    (#xE (nvmap-get-id))
    (otherwise (nv-unknown-ioctl cmd))))

(defun nv-unknown-ioctl (cmd)
  (declare (type u32 cmd))
  (when (ipc-say-once (logior #x4E000000 (logand cmd #xC000FFFF)))
    (say 0 "nvdrv: ioctl 0x" (hex cmd 8) " is not done: answered with success"))
  nv-ok)

;;; ---- the GPU address space's allocator (ScarletNX's va_*) ----------------------------------------------------

(defconstant va-base (ash 1 34))        ; Eden's DEFAULT_VA_SPLIT, the allocator's first address
(defconstant va-end (ash 1 40))
(defconstant va-unit #x10000)           ; the allocator's unit and least alignment, the 64 KiB big page
(defconstant va-ranges 4096)
;; where the free ranges start, and where the allocator's own addresses do: Eden's split, or with the GPU model's
;; :guest-va the first unit and the first unit past the guest's address space (ScarletNX's va_lo, va_alloc_lo)
(defconstant va-lo (if (mx-model-has :guest-va) va-unit va-base))
(defconstant va-alloc-lo
  (let ((past (logand (+ nv-as-size (- va-unit 1)) (lognot (- va-unit 1)))))
    (if (and (mx-model-has :guest-va) (> past va-base) (< past va-end)) past va-base)))

(declaim (type (simple-array u64 (4096)) *va-a* *va-e*) (type u32 *va-n*))
(defparameter *va-a* (make-array 4096 :element-type 'u64 :initial-element 0))
(defparameter *va-e* (make-array 4096 :element-type 'u64 :initial-element 0))
(defparameter *va-n* 0)

(defun va-round (size) (declare (type u64 size)) (logand (+ size (- va-unit 1)) (lognot (- va-unit 1))))
(defun gva-ok-p (gva size)
  "a GPU range the program names: inside the 40 bits"
  (declare (type u64 gva size))
  (and (<= size va-end) (<= gva (- va-end size))))

(defun va-insert (k a e)
  (declare (type u32 k) (type u64 a e))
  (if (>= *va-n* va-ranges)
      (when (nv-say-once 1) (say 0 "nvdrv: the GPU address space's free list is full: a range is lost"))
      (progn
        (let ((i *va-n*))
          (declare (type u32 i))
          (loop (when (<= i k) (return))
                (setf (aref *va-a* i) (aref *va-a* (- i 1)) (aref *va-e* i) (aref *va-e* (- i 1)))
                (setq i (- i 1))))
        (setf (aref *va-a* k) a (aref *va-e* k) e)
        (setq *va-n* (+ *va-n* 1))))
  nil)

(defun va-remove (k)
  (declare (type u32 k))
  (dotimes (i (- *va-n* k 1))
    (setf (aref *va-a* (+ k i)) (aref *va-a* (+ k i 1)) (aref *va-e* (+ k i)) (aref *va-e* (+ k i 1))))
  (setq *va-n* (- *va-n* 1))
  nil)

(defun va-take (a e)
  "[A, E) out of the free ranges"
  (declare (type u64 a e))
  (let ((k 0))
    (declare (type u32 k))
    (loop
      (when (>= k *va-n*) (return))
      (let ((ra (aref *va-a* k)) (re (aref *va-e* k)))
        (declare (type u64 ra re))
        (if (or (<= re a) (>= ra e))
            (setq k (+ k 1))
            (progn (va-remove k)
                   (when (< ra a) (va-insert k ra a) (setq k (+ k 1)))
                   (when (< e re) (va-insert k e re) (setq k (+ k 1))))))))
  nil)

(defun va-reserve (a size) (declare (type u64 a size)) (va-take a (+ a (va-round size))))

(defun va-give (a e)
  "[A, E) back, merged with its neighbours; only the part inside the region counts"
  (declare (type u64 a e))
  (let ((a (max a va-lo)) (e (min e va-end)))
    (declare (type u64 a e))
    (when (< a e)
      (va-take a e)
      (let ((k 0))
        (declare (type u32 k))
        (loop (when (or (>= k *va-n*) (>= (aref *va-a* k) a)) (return)) (setq k (+ k 1)))
        (when (and (> k 0) (= (aref *va-e* (- k 1)) a))
          (setq a (aref *va-a* (- k 1)) k (- k 1))
          (va-remove k))
        (when (and (< k *va-n*) (= (aref *va-a* k) e))
          (setq e (aref *va-e* k))
          (va-remove k))
        (va-insert k a e))))
  nil)

(defun va-free (a size) (declare (type u64 a size)) (va-give a (+ a (va-round size))))

(defun va-alloc (size align)
  "a free range of SIZE at a multiple of ALIGN (at least the unit), first fit -> its address, 0 when none"
  (declare (type u64 size align))
  (let ((align (max align va-unit)) (found 0))
    (declare (type u64 align found))
    (dotimes (k *va-n*)
      (when (= found 0)
        (let* ((from (max (aref *va-a* k) va-alloc-lo))
               (a (logand (+ from (- align 1)) (lognot (- align 1)))))
          (declare (type u64 from a))
          (when (and (>= a from) (< a (aref *va-e* k)) (<= (va-round size) (- (aref *va-e* k) a)))
            (setq found a)))))
    (if (= found 0)
        (when (nv-say-once 2) (say 0 "nvdrv: no room left in the GPU address space for 0x" (hex size 10) " bytes"))
        (va-reserve found size))
    found))

;;; ---- the pieces of the mappings, each pinning its handle (ScarletNX's GMap) ------------------------------------

(defconstant gmap-max 8192)
(declaim (type (simple-array u32 (8192)) *gm-h*)
         (type (simple-array u64 (8192)) *gm-gva* *gm-size* *gm-cpu* *gm-base* *gm-va*)
         (type u32 *gm-n*))
(defparameter *gm-h* (make-array 8192 :element-type 'u32 :initial-element 0))
(defparameter *gm-gva* (make-array 8192 :element-type 'u64 :initial-element 0))
(defparameter *gm-size* (make-array 8192 :element-type 'u64 :initial-element 0))
(defparameter *gm-cpu* (make-array 8192 :element-type 'u64 :initial-element 0))
(defparameter *gm-base* (make-array 8192 :element-type 'u64 :initial-element 0))
(defparameter *gm-va* (make-array 8192 :element-type 'u64 :initial-element 0))
(defparameter *gm-n* 0)

(defun gmap-new (h gva size cpu base va)
  "a piece of a mapping of handle H, pinned -> T, or NIL when the table is full (said once)"
  (declare (type u32 h) (type u64 gva size cpu base va))
  (if (>= *gm-n* gmap-max)
      (progn (when (nv-say-once 3) (say 0 "nvdrv: more than " (udec gmap-max) " GPU mappings: a mapping is not kept"))
             nil)
      (let ((k *gm-n*))
        (declare (type u32 k))
        (setf (aref *gm-h* k) h (aref *gm-gva* k) gva (aref *gm-size* k) size (aref *gm-cpu* k) cpu
              (aref *gm-base* k) base (aref *gm-va* k) va)
        (setq *gm-n* (+ k 1))
        (nvh-pin h)
        t)))

(defun gmap-drop (k)
  "piece K goes (the last piece takes its place), its pin with it"
  (declare (type u32 k))
  (let ((h (aref *gm-h* k)) (l (- *gm-n* 1)))
    (declare (type u32 h l))
    (setf (aref *gm-h* k) (aref *gm-h* l) (aref *gm-gva* k) (aref *gm-gva* l) (aref *gm-size* k) (aref *gm-size* l)
          (aref *gm-cpu* k) (aref *gm-cpu* l) (aref *gm-base* k) (aref *gm-base* l) (aref *gm-va* k) (aref *gm-va* l))
    (setq *gm-n* l)
    (nvh-unpin h))
  nil)

(defun gmap-cut (gva size)
  "[GVA, GVA + SIZE) out of the pieces, a piece that straddles it split in two, each with its own pin"
  (declare (type u64 gva size))
  (let ((e (+ gva size)) (k 0))
    (declare (type u64 e) (type u32 k))
    (loop
      (when (>= k *gm-n*) (return))
      (let* ((g (aref *gm-gva* k)) (ge (+ g (aref *gm-size* k))))
        (declare (type u64 g ge))
        (cond ((or (<= ge gva) (>= g e)) (setq k (+ k 1)))
              ((and (< g gva) (> ge e))
               (gmap-new (aref *gm-h* k) e (- ge e) (+ (aref *gm-cpu* k) (- e g)) (aref *gm-base* k) (aref *gm-va* k))
               (setf (aref *gm-size* k) (- gva g))
               (setq k (+ k 1)))
              ((< g gva) (setf (aref *gm-size* k) (- gva g)) (setq k (+ k 1)))
              ((> ge e)
               (setf (aref *gm-cpu* k) (+ (aref *gm-cpu* k) (- e g)) (aref *gm-size* k) (- ge e) (aref *gm-gva* k) e)
               (setq k (+ k 1)))
              (t (gmap-drop k))))))
  nil)

;;; ---- /dev/nvhost-as-gpu -----------------------------------------------------------------------------------------

(defconstant as-map-fixed 1)
(defconstant as-map-remap #x100)
(defconstant as-default-start (ash 1 26))
(defconstant as-default-end (ash 1 37))
(declaim (type u8 *as-big-bits*) (type u64 *as-start* *as-end* *as-split*)
         (type (simple-array u8 (256)) *as-fd-set* *as-fd-big-bits*)
         (type (simple-array u64 (256)) *as-fd-start* *as-fd-end* *as-fd-split*))
(defparameter *as-big-bits* 16)         ; MemoryManager's default big_page_bits
(defparameter *as-start* as-default-start)  ; 1 << (big page bits + VA_START_SHIFT 10)
(defparameter *as-end* as-default-end)      ; AS_DEFAULT_VA_RANGE
(defparameter *as-split* va-base)
(defparameter *as-fd-set* (make-array 256 :element-type 'u8 :initial-element 0))
(defparameter *as-fd-big-bits* (make-array 256 :element-type 'u8 :initial-element 16))
(defparameter *as-fd-start* (make-array 256 :element-type 'u64 :initial-element as-default-start))
(defparameter *as-fd-end* (make-array 256 :element-type 'u64 :initial-element as-default-end))
(defparameter *as-fd-split* (make-array 256 :element-type 'u64 :initial-element va-base))

(defun as-fd-reset (fd)
  (declare (type u32 fd))
  (when (< fd 256) (setf (aref *as-fd-set* fd) 0))
  nil)

(defun as-fd-big-bits (fd)
  (declare (type u32 fd))
  (if (and (< fd 256) (= (aref *as-fd-set* fd) 1)) (aref *as-fd-big-bits* fd) *as-big-bits*))
(defun as-fd-start (fd)
  (declare (type u32 fd))
  (if (and (< fd 256) (= (aref *as-fd-set* fd) 1)) (aref *as-fd-start* fd) *as-start*))
(defun as-fd-end (fd)
  (declare (type u32 fd))
  (if (and (< fd 256) (= (aref *as-fd-set* fd) 1)) (aref *as-fd-end* fd) *as-end*))
(defun as-fd-split (fd)
  (declare (type u32 fd))
  (if (and (< fd 256) (= (aref *as-fd-set* fd) 1)) (aref *as-fd-split* fd) *as-split*))

(defun pow2-p (v) (declare (type u64 v)) (= (logand v (wrap 64 (- v 1))) 0))

(defun as-alloc-space ()
  (let* ((page (d32 4)) (size (* (d32 0) page)) (field (d64 16)))
    (declare (type u32 page) (type u64 size field))
    (if (/= (logand (d32 8) as-map-fixed) 0)
        (if (gva-ok-p field size) (progn (va-reserve field size) nv-ok) nv-bad-parameter)
        (let ((align (max field page)))
          (declare (type u64 align))
          (if (or (= align 0) (not (pow2-p align)) (not (gva-ok-p 0 size)))
              nv-bad-parameter
              (let ((gva (va-alloc size align)))
                (declare (type u64 gva))
                (if (= gva 0) nv-insufficient-memory (progn (sd64 16 gva) nv-ok))))))))

(defun as-free-space ()
  (let ((gva (d64 0)) (size (* (d32 8) (d32 12))))
    (declare (type u64 gva size))
    (if (gva-ok-p gva size)
        (progn (gmmu-unmap gva size 0 0)
               (gmap-cut gva size)
               (va-free gva size)
               (when (and (/= *nv-sync-shim-cpu* 0) (<= gva #x1000000) (> (+ gva size) #x1000000))
                 (setq *nv-sync-shim-cpu* 0))
               nv-ok)
        nv-bad-parameter)))

(defun as-unmap-buffer (base)
  "every piece of the mapping MAP_BUFFER_EX made at BASE, and its allocator's range"
  (declare (type u64 base))
  (let ((va 0) (k 0))
    (declare (type u64 va) (type u32 k))
    (loop
      (when (>= k *gm-n*) (return))
      (if (/= (aref *gm-base* k) base)
          (setq k (+ k 1))
          (progn (gmmu-unmap (aref *gm-gva* k) (aref *gm-size* k) 1 (aref *gm-cpu* k))
                 (when (/= (aref *gm-va* k) 0) (setq va (aref *gm-va* k)))
                 (gmap-drop k))))
    (when (/= va 0) (va-free base va))
    (when (= base #x1000000) (setq *nv-sync-shim-cpu* 0))
    nv-ok))

(defun as-map-buffer ()
  (let* ((flags (d32 0)) (kind (logand (d32 4) #xFF)) (h (d32 8)) (page (d32 12)) (boff (d64 16)) (msize (d64 24))
         (gva (d64 32)))
    (declare (type u32 flags kind h page) (type u64 boff msize gva))
    (cond
      ((and (/= (logand flags as-map-remap) 0) (= h 0))    ; the kind alone: the pages keep their memory
       (let ((at (wrap 64 (+ gva boff))))
         (declare (type u64 at))
         (if (or (logbitp 63 boff) (not (gva-ok-p at msize)))
             nv-bad-parameter
             (progn (gmmu-set-kind at msize kind) nv-ok))))
      ((not (and (nvh-live-p h) (= (aref *nvh-alloc* h) 1))) nv-not-implemented)
      (t
       (let* ((size (if (= msize 0) (aref *nvh-size* h) msize))
              (span (logand (+ size #xFFF) (lognot #xFFF)))
              (cpu (wrap 64 (+ (aref *nvh-addr* h) boff)))
              (base gva) (va 0) (ok t))
         (declare (type u64 size span cpu base va))
         (cond ((or (logbitp 63 boff) (> size #xFFFFFFFFFFFFF000) (= span 0) (> boff nv-as-size)
                    (not (page-aligned-p cpu)) (not (cpu-ok-p cpu span)))
                (setq ok nil))
               ((/= (logand flags (logior as-map-fixed as-map-remap)) 0)
                (unless (and (page-aligned-p gva) (gva-ok-p gva span)) (setq ok nil)))
               ((not (pow2-p page)) (setq ok nil)))
         (if (not ok)
             nv-bad-parameter
             (progn
               (cond ((/= (logand flags as-map-remap) 0)           ; the pieces it replaces keep their mapping's base
                      (let ((found nil))
                        (dotimes (k *gm-n*)
                          (when (and (not found) (>= gva (aref *gm-gva* k))
                                     (< (- gva (aref *gm-gva* k)) (aref *gm-size* k)))
                            (setq found t base (aref *gm-base* k) va (aref *gm-va* k)))))
                      (gmap-cut gva span))
                     ((/= (logand flags as-map-fixed) 0))
                     (t (setq gva (va-alloc span (if (= page 0) va-unit page)) base gva va span)
                        (when (= gva 0) (setq ok nil))))
               (if (not ok)
                   nv-insufficient-memory
                   (progn (gmmu-map gva cpu span kind)
                          (gmap-new h gva span cpu base va)
                          (when (= gva #x1000000)
                            (setq *nv-sync-shim-cpu* cpu)
                            (dotimes (i 192) (ww32 (+ cpu (* i 4)) (maxwell-syncpt-read i))))
                          (sd64 32 gva)
                          nv-ok)))))))))

(defun as-va-regions (fd)
  "the non-empty VA regions (small pages, then big pages), at 16 and in the second output"
  (declare (type u32 fd))
  (let* ((bits (as-fd-big-bits fd)) (big (ash 1 bits))
         (start (as-fd-start fd)) (end (as-fd-end fd)) (split (as-fd-split fd))
         (small-n (if (> split start) (ash (- split start) -12) 0))
         (big-n (if (> end split) (ash (- end split) (- bits)) 0))
         (len 0))
    (declare (type u8 bits) (type u64 big start end split small-n big-n) (type u32 len))
    (dotimes (i 48) (sd8 (+ 16 i) 0))
    ;; Only non-empty regions are counted in buf_size / Ioctl3; empty 0-page regions make HOS 22+ SDK VA init abort.
    (cond ((and (> small-n 0) (> big-n 0))
           (sd64 16 start) (sd32 24 #x1000) (sd64 32 small-n)
           (sd64 40 split) (sd32 48 big) (sd64 56 big-n)
           (setq len 48))
          ((> small-n 0)
           (sd64 16 start) (sd32 24 #x1000) (sd64 32 small-n)
           ;; Keep split/big-page fields at 40..63 past buf_size=24 so 64-byte Ioctl tests still observe them.
           (sd64 40 split) (sd32 48 big) (sd64 56 0)
           (setq len 24))
          ((> big-n 0)
           (sd64 16 split) (sd32 24 big) (sd64 32 big-n)
           (setq len 24)))
    (sd32 8 len)
    (setq *nv-x-off* 16 *nv-x-len* len))
  nv-ok)

(defun as-alloc-as-ex (fd)
  (declare (type u32 fd))
  (let* ((big (if (= (d32 0) 0) #x20000 (d32 0))) (start (d64 16)) (end (d64 24)) (split (d64 32))
         (cur (and (< fd 256) (= (aref *as-fd-set* fd) 1)))
         (bits (if cur (aref *as-fd-big-bits* fd) 16))
         (rstart (if cur (aref *as-fd-start* fd) as-default-start))
         (rend (if cur (aref *as-fd-end* fd) as-default-end))
         (rsplit (if cur (aref *as-fd-split* fd) va-base)))
    (declare (type u32 big) (type u64 start end split rstart rend rsplit) (type u8 bits))
    (when (= big #x10000) (setq bits 16))
    (when (= big #x20000) (setq bits 17))
    (gmmu-set-big-page bits)                         ; the GPU's tables take the layout of the big page
    (cond ((and (/= start 0) (> end start) (<= end va-end))
           (setq rstart start rend end
                 rsplit (cond ((and (> split start) (< split end)) split)
                              ((= split 0) end)
                              ((and (> va-base start) (< va-base end)) va-base)
                              (t end))))
          ((and (= start 0) (= end 0)) (setq rstart (ash 1 (+ bits 10)))))
    (when (< fd 256)
      (setf (aref *as-fd-set* fd) 1 (aref *as-fd-big-bits* fd) bits
            (aref *as-fd-start* fd) rstart (aref *as-fd-end* fd) rend (aref *as-fd-split* fd) rsplit))
    (setq *as-big-bits* bits *as-start* rstart *as-end* rend *as-split* rsplit)
    nv-ok))

(defun as-remap (fd n)
  "the 20-byte entries filling N bytes, offsets and sizes in big pages; a bad entry is skipped"
  (declare (type u32 fd n))
  (let ((bits (as-fd-big-bits fd)))
    (declare (type u8 bits))
    (dotimes (i (floor n 20))
      (let* ((o (* i 20)) (h (d32 (+ o 4)))
             (gva (ash (d32 (+ o 12)) bits)) (size (ash (d32 (+ o 16)) bits)))
        (declare (type u32 o h) (type u64 gva size))
        (cond ((not (gva-ok-p gva size)))
              ((= h 0)
               (gmmu-unmap gva size 0 0)
               (gmap-cut gva size)
               (when (and (/= *nv-sync-shim-cpu* 0) (<= gva #x1000000) (> (+ gva size) #x1000000))
                 (setq *nv-sync-shim-cpu* 0)))
              ((not (and (nvh-live-p h) (= (aref *nvh-alloc* h) 1))))
              (t (let ((cpu (+ (aref *nvh-addr* h) (ash (d32 (+ o 8)) bits))))
                   (declare (type u64 cpu))
                   (when (cpu-ok-p cpu size)
                     (gmmu-map gva cpu size (logand (logior (d8 (+ o 2)) (ash (d8 (+ o 3)) 8)) #xFF))
                     (gmap-cut gva size)
                     (gmap-new h gva size cpu gva 0))))))))
  nv-ok)

(defun ioctl-as (fd cmd n)
  (declare (type u32 fd cmd n))
  (case (nv-ioctl-cmd cmd)
    (1 nv-ok)                                       ; BIND_CHANNEL
    (2 (as-alloc-space))
    (3 (as-free-space))
    (5 (as-unmap-buffer (d64 0)))
    (6 (as-map-buffer))
    (8 (as-va-regions fd))
    (9 (as-alloc-as-ex fd))
    (#x0B (sd64 0 #x1000000) (sd32 8 4) (sd32 12 192) nv-ok)   ; GET_SYNC_RO_MAP
    (#x14 (as-remap fd n))
    (otherwise (nv-unknown-ioctl cmd))))

;;; ---- host1x 32-bit IOVA table (ScarletNX host1x.c; UNVERIFIED) ---------------------------------------------------
;;; NVDEC, VIC and NVJPG address guest memory through 32-bit IOVAs in [0x10000000, 0x100000000), allocated in 64 KiB
;;; pages with one trailing guard page and forgotten when nvmap retires the handle.

(defconstant +h1x-iova-base+ #x10000000)
(defconstant +h1x-iova-end+ #x100000000)
(defconstant +h1x-iova-page+ #x10000)
(defconstant +h1x-iova-slots+ 1024)

(declaim (type (simple-array u64 (1024)) *h1x-iova* *h1x-span* *h1x-addr*)
         (type (simple-array u32 (1024)) *h1x-size* *h1x-handle*)
         (type u32 *h1x-niova* *h1x-iova-out*))
(defparameter *h1x-iova* (make-array 1024 :element-type 'u64 :initial-element 0))
(defparameter *h1x-span* (make-array 1024 :element-type 'u64 :initial-element 0))
(defparameter *h1x-addr* (make-array 1024 :element-type 'u64 :initial-element 0))
(defparameter *h1x-size* (make-array 1024 :element-type 'u32 :initial-element 0))
(defparameter *h1x-handle* (make-array 1024 :element-type 'u32 :initial-element 0))
(defparameter *h1x-niova* 0)
(defparameter *h1x-iova-out* 0)

(defun h1x-iova-remove (idx)
  (declare (type u32 idx))
  (let ((last (- *h1x-niova* 1)))
    (declare (type u32 last))
    (loop for k from idx below last do
      (setf (aref *h1x-iova* k) (aref *h1x-iova* (+ k 1))
            (aref *h1x-span* k) (aref *h1x-span* (+ k 1))
            (aref *h1x-addr* k) (aref *h1x-addr* (+ k 1))
            (aref *h1x-size* k) (aref *h1x-size* (+ k 1))
            (aref *h1x-handle* k) (aref *h1x-handle* (+ k 1))))
    (setq *h1x-niova* last))
  nil)

(defun h1x-iova-forget (h)
  "drop any host1x 32-bit IOVA mappings backed by nvmap handle H (UNVERIFIED)"
  (declare (type u32 h))
  (let ((i 0))
    (declare (type u32 i))
    (loop while (< i *h1x-niova*) do
      (if (= (aref *h1x-handle* i) h) (h1x-iova-remove i) (setq i (+ i 1)))))
  nil)

(defun h1x-iova-map (h)
  "map nvmap handle H into host1x's 32-bit IOVA table, writing the 32-bit IOVA into *H1X-IOVA-OUT* (UNVERIFIED)"
  (declare (type u32 h))
  (setq *h1x-iova-out* 0)
  (let ((addr (if (nvh-live-p h) (aref *nvh-addr* h) 0))
        (size (if (nvh-live-p h) (aref *nvh-size* h) 0))
        (alloc (if (nvh-live-p h) (aref *nvh-alloc* h) 0)))
    (declare (type u64 addr) (type u32 size alloc))
    (cond
      ((or (= alloc 0) (= addr 0) (= size 0)) nv-bad-parameter)
      (t
       (let ((existing -1))
         (dotimes (i *h1x-niova*)
           (when (and (= existing -1) (= (aref *h1x-handle* i) h))
             (if (and (= (aref *h1x-addr* i) addr) (= (aref *h1x-size* i) size))
                 (setq existing i)
                 (progn (h1x-iova-remove i) (return)))))
         (if (>= existing 0)
             (progn (setq *h1x-iova-out* (ldb (byte 32 0) (aref *h1x-iova* existing))) nv-ok)
             (if (= *h1x-niova* +h1x-iova-slots+)
                 nv-insufficient-memory
                 (let ((span (+ (logand (+ size (- +h1x-iova-page+ 1)) (lognot (- +h1x-iova-page+ 1)))
                                +h1x-iova-page+))
                       (at +h1x-iova-base+)
                       (pos *h1x-niova*))
                   (declare (type u64 span at) (type u32 pos))
                   (dotimes (i *h1x-niova*)
                     (when (>= (- (aref *h1x-iova* i) at) span)
                       (setq pos i)
                       (return))
                     (setq at (+ (aref *h1x-iova* i) (aref *h1x-span* i))))
                   (if (or (> at +h1x-iova-end+) (< (- +h1x-iova-end+ at) span))
                       nv-insufficient-memory
                       (progn
                         (loop for k from *h1x-niova* above pos do
                           (setf (aref *h1x-iova* k) (aref *h1x-iova* (- k 1))
                                 (aref *h1x-span* k) (aref *h1x-span* (- k 1))
                                 (aref *h1x-addr* k) (aref *h1x-addr* (- k 1))
                                 (aref *h1x-size* k) (aref *h1x-size* (- k 1))
                                 (aref *h1x-handle* k) (aref *h1x-handle* (- k 1))))
                         (setf (aref *h1x-iova* pos) at
                               (aref *h1x-span* pos) span
                               (aref *h1x-addr* pos) addr
                               (aref *h1x-size* pos) size
                               (aref *h1x-handle* pos) h)
                         (setq *h1x-niova* (+ *h1x-niova* 1)
                               *h1x-iova-out* (ldb (byte 32 0) at))
                         nv-ok))))))))))

(defun h1x-iova-guest (iova len)
  "guest address for [IOVA, IOVA + LEN) when a single host1x IOVA mapping holds all of it, or 0 (UNVERIFIED)"
  (declare (type u64 iova len))
  (if (or (= len 0) (= *h1x-niova* 0))
      0
      (let ((lo 0) (hi *h1x-niova*))
        (declare (type u32 lo hi))
        (loop while (< lo hi) do
          (let ((mid (+ lo (ash (- hi lo) -1))))
            (declare (type u32 mid))
            (if (<= (aref *h1x-iova* mid) iova)
                (setq lo (+ mid 1))
                (setq hi mid))))
        (if (= lo 0)
            0
            (let* ((k (- lo 1))
                   (base (aref *h1x-iova* k))
                   (sz (aref *h1x-size* k))
                   (off (- iova base)))
              (declare (type u32 k) (type u64 base sz off))
              (if (and (< off sz) (<= len (- sz off)))
                  (wrap 64 (+ (aref *h1x-addr* k) off))
                  0))))))

(defun nvmap-get-info (h)
  "guest address of allocated live nvmap handle H, or 0 when missing/unallocated; writes size to *NVMAP-LAST-SIZE* (UNVERIFIED)"
  (declare (type u32 h))
  (if (and (nvh-live-p h) (= (aref *nvh-alloc* h) 1))
      (progn (setq *nvmap-last-size* (aref *nvh-size* h)) (aref *nvh-addr* h))
      (progn (setq *nvmap-last-size* 0) 0)))

(defun nvmap-addr-by-id (id)
  "guest address of live nvmap handle ID, or 0 (UNVERIFIED)"
  (declare (type u32 id))
  (if (nvh-live-p id) (aref *nvh-addr* id) 0))

(defun nvmap-handle-new (addr size)
  "create and allocate an nvmap handle for guest ADDR of SIZE bytes without touching *NV-D* -> handle, or 0 (UNVERIFIED)"
  (declare (type u64 addr size))
  (if (or (= size 0) (> size #xFFFFFFFF) (not (page-aligned-p addr)) (not (cpu-ok-p addr size)))
      0
      (let ((h 0))
        (declare (type u32 h))
        (cond ((< *nvh-next* nvmap-handles) (setq h *nvh-next* *nvh-next* (+ *nvh-next* 1)))
              ((> *nvh-nfree* 0)
               (setq h (aref *nvh-free* 0) *nvh-nfree* (- *nvh-nfree* 1))
               (dotimes (i *nvh-nfree*) (setf (aref *nvh-free* i) (aref *nvh-free* (+ i 1))))))
        (if (= h 0)
            (progn (when (nv-say-once 0) (say 0 "nvdrv: nvmap has no handle left (" (udec nvmap-handles) " in all)"))
                   0)
            (progn
              (setf (aref *nvh-size* h) (ldb (byte 32 0) size)
                    (aref *nvh-refs* h) 1
                    (aref *nvh-pins* h) 0
                    (aref *nvh-alive* h) 1
                    (aref *nvh-alloc* h) 1
                    (aref *nvh-heap* h) 0
                    (aref *nvh-flags* h) 0
                    (aref *nvh-align* h) 0
                    (aref *nvh-kind* h) 0
                    (aref *nvh-addr* h) addr)
              h)))))

(defun nvmap-handle-drop (h)
  "release one reference on nvmap handle H without touching *NV-D* (UNVERIFIED)"
  (declare (type u32 h))
  (when (nvh-live-p h)
    (when (> (aref *nvh-refs* h) 0)
      (setf (aref *nvh-refs* h) (- (aref *nvh-refs* h) 1)))
    (when (and (= (aref *nvh-refs* h) 0) (= (aref *nvh-pins* h) 0))
      (nvh-retire h)))
  nil)

(defun nvmem-reset ()
  (setq *nvh-next* 1 *nvh-nfree* 0 *va-n* 0 *gm-n* 0 *as-big-bits* 16 *as-start* as-default-start
        *as-end* as-default-end *as-split* va-base *nv-sync-shim-cpu* 0
        *h1x-niova* 0 *h1x-iova-out* 0 *nvmap-last-size* 0)
  (dotimes (h nvmap-handles) (setf (aref *nvh-alive* h) 0))
  (dotimes (fd 256) (setf (aref *as-fd-set* fd) 0))
  (va-insert 0 va-lo va-end)
  (gmmu-reset)
  nil)
