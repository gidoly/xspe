;;;; draw.lisp - NVN draws, clears and compute dispatch, writing Maxwell 3D and Compute methods.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/gpu/nvn/nvn_draw.c, src/dev/gpu/nvgpu/draw.lisp and
;;;; src/dev/gpu/nvgpu/compute.lisp ([SCARLETNX], [OPENGPUDOC] clb197.h, clb1c0.h).

(in-package :sys.nx.nvn)

;;; ---- topology & index helpers ------------------------------------------------------------------------------

(defun nvn-mx-topology (mode)
  "NVNdrawPrimitive (0..14) -> Maxwell 3D BEGIN OP (matches 1:1 in clb197.h)"
  (declare (type (unsigned-byte 32) mode))
  (if (<= mode 14)
      mode
      (progn
        (strongly (machine)
          (when (nvn-refuse 11)
            (say 0 "nvn: draw primitive " (udec mode) " is past 14 (PATCHES): using TRIANGLES (4)")))
        (mxv :3d begin op triangles))))

(defun nvn-index-bytes (type)
  "NVNindexType (0=u8, 1=u16, 2=u32) -> bytes per index"
  (declare (type (unsigned-byte 32) type))
  (case type (0 1) (1 2) (otherwise 4)))

(defun nvn-emit-begin-end (cb op instances)
  "emit a single hardware-instanced Maxwell 3D BEGIN/END pair for INSTANCES instances (no-op when 0)"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) op instances))
  (when (> instances 0)
    (let ((first-word (logior (logand op #xFFFF) (ash (mxv :3d begin instance-id first) 26))))
      (declare (type (unsigned-byte 32) first-word))
      (with-nvn-emit-batch (cb 5)
        (when (/= instances 1)
          (put-1 +nvn-sub-3d+ (mxr :3d set-reserved-sw-method00) instances))
        (put-1 +nvn-sub-3d+ (mxr :3d begin) first-word)
        (put-imm +nvn-sub-3d+ (mxr :3d end) 0))))
  nil)

;;; ---- direct & indexed draws --------------------------------------------------------------------------------

(defun nvn-emit-draw-bases (cb base-vertex base-instance)
  "write BASE-VERTEX and BASE-INSTANCE into stage 0 constant bank 0 (#x640/#x644) for gl_BaseVertex/gl_BaseInstance"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) base-vertex base-instance))
  (let ((gva (nvn-bank-gpu +nvn-stage-vertex+ 0)))
    (declare (type (unsigned-byte 64) gva))
    (with-nvn-emit-batch (cb 8)
      (put-inc +nvn-sub-3d+ (mxr :3d set-constant-buffer-selector-a) 4)
      (put +bank0-select+)
      (put (ldb (byte 8 32) gva))
      (put (ldb (byte 32 0) gva))
      (put +bank-base-vertex+)
      (put-2 +nvn-sub-3d+ (mxr :3d load-constant-buffer 0) base-vertex base-instance)))
  nil)

(defun nvn-emit-draw-arrays-fast (cb mode first count base-instance instance-count)
  "emit an arrays draw in a single hoisted pushbuffer batch, skipping redundant draw-base writes"
  (declare (type (unsigned-byte 64) cb)
           (type (unsigned-byte 32) mode first count base-instance instance-count))
  (let* ((op (nvn-mx-topology mode))
         (slot (nvn-rec-prepare cb))
         (valid (aref *nvn-rec-valid* slot))
         (need-bases (or (= (logand valid 1) 0)
                         (/= (aref *nvn-rec-bv* slot) 0)
                         (/= (aref *nvn-rec-bi* slot) base-instance)))
         (first-word (logior (logand op #xFFFF) (ash (mxv :3d begin instance-id first) 26)))
         (b0 (nvn-bank-gpu +nvn-stage-vertex+ 0)))
    (declare (type (unsigned-byte 32) op slot valid first-word) (type (unsigned-byte 64) b0))
    (when (with-nvn-emit-batch (cb 18)
            (when need-bases
              (put-inc +nvn-sub-3d+ (mxr :3d set-constant-buffer-selector-a) 4)
              (put +bank0-select+)
              (put (ldb (byte 8 32) b0))
              (put (ldb (byte 32 0) b0))
              (put +bank-base-vertex+)
              (put-2 +nvn-sub-3d+ (mxr :3d load-constant-buffer 0) 0 base-instance)
              (put-1 +nvn-sub-3d+ (mxr :3d set-global-base-instance-index) base-instance))
            (put-2 +nvn-sub-3d+ (mxr :3d set-vertex-array-start) first count)
            (when (/= instance-count 1)
              (put-1 +nvn-sub-3d+ (mxr :3d set-reserved-sw-method00) instance-count))
            (put-1 +nvn-sub-3d+ (mxr :3d begin) first-word)
            (put-imm +nvn-sub-3d+ (mxr :3d end) 0))
      (when need-bases
        (setf (aref *nvn-rec-bv* slot) 0
              (aref *nvn-rec-bi* slot) base-instance
              (aref *nvn-rec-valid* slot) (logior valid 1)))))
  nil)

(defun nvn-cmd-draw-arrays (cb mode first count)
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) mode first count))
  (when (and (> count 0) (< count #x80000000))
    (nvn-emit-draw-arrays-fast cb mode first count 0 1))
  nil)

(defun nvn-cmd-draw-arrays-instanced (cb mode first count base-instance instance-count)
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) mode first count base-instance instance-count))
  (when (and (> count 0) (< count #x80000000) (> instance-count 0) (< instance-count #x80000000))
    (nvn-emit-draw-arrays-fast cb mode first count base-instance instance-count))
  nil)

(defun nvn-emit-index-setup (cb type count index-buffer base-vertex)
  (declare (type (unsigned-byte 64) cb index-buffer) (type (unsigned-byte 32) type count base-vertex))
  (let* ((ibytes (nvn-index-bytes type))
         (total (* (wrap 64 count) ibytes))
         (limit (if (> total 0) (+ index-buffer total -1) index-buffer)))
    (declare (type (unsigned-byte 32) ibytes) (type (unsigned-byte 64) total limit))
    (with-nvn-emit-batch (cb 12)
      (put-addr +nvn-sub-3d+ (mxr :3d set-index-buffer-a) index-buffer)
      (mx-model-case
       (:ga10f (put-addr +nvn-sub-3d+ (mxr :3d set-index-buffer-size-a) total))
       (t (put-addr +nvn-sub-3d+ (mxr :3d set-index-buffer-c) limit)))
      (put-1 +nvn-sub-3d+ (mxr :3d set-index-buffer-e) (logand type 3))
      (put-1 +nvn-sub-3d+ (mxr :3d set-index-buffer-f) 0)
      (put-1 +nvn-sub-3d+ (mxr :3d set-global-base-vertex-index) base-vertex)
      (put-1 +nvn-sub-3d+ (mxr :3d draw-index-buffer) count)))
  nil)

(defun nvn-emit-draw-elements-fast (cb mode type count index-buffer base-vertex base-instance instance-count)
  "emit an indexed draw in a single hoisted pushbuffer batch, skipping redundant draw-base writes"
  (declare (type (unsigned-byte 64) cb index-buffer)
           (type (unsigned-byte 32) mode type count base-vertex base-instance instance-count))
  (let* ((op (nvn-mx-topology mode))
         (slot (nvn-rec-prepare cb))
         (valid (aref *nvn-rec-valid* slot))
         (need-bases (or (= (logand valid 1) 0)
                         (/= (aref *nvn-rec-bv* slot) base-vertex)
                         (/= (aref *nvn-rec-bi* slot) base-instance)))
         (need-gbv (or (= (logand valid 2) 0)
                       (/= (aref *nvn-rec-gbv* slot) base-vertex)))
         (ibytes (nvn-index-bytes type))
         (total (* (wrap 64 count) ibytes))
         (limit (if (> total 0) (+ index-buffer total -1) index-buffer))
         (first-word (logior (logand op #xFFFF) (ash (mxv :3d begin instance-id first) 26)))
         (b0 (nvn-bank-gpu +nvn-stage-vertex+ 0)))
    (declare (type (unsigned-byte 32) op slot valid ibytes first-word)
             (type (unsigned-byte 64) total limit b0))
    (when (with-nvn-emit-batch (cb 27)
            (when need-bases
              (put-inc +nvn-sub-3d+ (mxr :3d set-constant-buffer-selector-a) 4)
              (put +bank0-select+)
              (put (ldb (byte 8 32) b0))
              (put (ldb (byte 32 0) b0))
              (put +bank-base-vertex+)
              (put-2 +nvn-sub-3d+ (mxr :3d load-constant-buffer 0) base-vertex base-instance)
              (put-1 +nvn-sub-3d+ (mxr :3d set-global-base-instance-index) base-instance))
            (put-addr +nvn-sub-3d+ (mxr :3d set-index-buffer-a) index-buffer)
            (mx-model-case
             (:ga10f (put-addr +nvn-sub-3d+ (mxr :3d set-index-buffer-size-a) total))
             (t (put-addr +nvn-sub-3d+ (mxr :3d set-index-buffer-c) limit)))
            (put-1 +nvn-sub-3d+ (mxr :3d set-index-buffer-e) (logand type 3))
            (put-1 +nvn-sub-3d+ (mxr :3d set-index-buffer-f) 0)
            (when need-gbv
              (put-1 +nvn-sub-3d+ (mxr :3d set-global-base-vertex-index) base-vertex))
            (put-1 +nvn-sub-3d+ (mxr :3d draw-index-buffer) count)
            (when (/= instance-count 1)
              (put-1 +nvn-sub-3d+ (mxr :3d set-reserved-sw-method00) instance-count))
            (put-1 +nvn-sub-3d+ (mxr :3d begin) first-word)
            (put-imm +nvn-sub-3d+ (mxr :3d end) 0))
      (when (or need-bases need-gbv)
        (let ((nv valid))
          (declare (type (unsigned-byte 32) nv))
          (when need-bases
            (setf (aref *nvn-rec-bv* slot) base-vertex
                  (aref *nvn-rec-bi* slot) base-instance)
            (setq nv (logior nv 1)))
          (when need-gbv
            (setf (aref *nvn-rec-gbv* slot) base-vertex)
            (setq nv (logior nv 2)))
          (setf (aref *nvn-rec-valid* slot) nv)))))
  nil)

(defun nvn-cmd-draw-elements (cb mode type count index-buffer)
  (declare (type (unsigned-byte 64) cb index-buffer) (type (unsigned-byte 32) mode type count))
  (when (and (> count 0) (< count #x80000000))
    (nvn-emit-draw-elements-fast cb mode type count index-buffer 0 0 1))
  nil)

(defun nvn-cmd-draw-elements-base-vertex (cb mode type count index-buffer base-vertex)
  (declare (type (unsigned-byte 64) cb index-buffer) (type (unsigned-byte 32) mode type count base-vertex))
  (when (and (> count 0) (< count #x80000000))
    (nvn-emit-draw-elements-fast cb mode type count index-buffer base-vertex 0 1))
  nil)

(defun nvn-cmd-draw-elements-instanced (cb mode type count index-buffer base-vertex base-instance instance-count)
  (declare (type (unsigned-byte 64) cb index-buffer)
           (type (unsigned-byte 32) mode type count base-vertex base-instance instance-count))
  (when (and (> count 0) (< count #x80000000) (> instance-count 0) (< instance-count #x80000000))
    (nvn-emit-draw-elements-fast cb mode type count index-buffer base-vertex base-instance instance-count))
  nil)

;;; ---- clears ------------------------------------------------------------------------------------------------

(defun nvn-cmd-clear-color (cb index color-addr mask)
  "clear colour target INDEX to 4 words at COLOR-ADDR with channel bitmask MASK (R=1 G=2 B=4 A=8)"
  (declare (type (unsigned-byte 64) cb color-addr) (type (unsigned-byte 32) index mask))
  (let ((cs (logior (if (logbitp 0 mask) (ash 1 2) 0)
                    (if (logbitp 1 mask) (ash 1 3) 0)
                    (if (logbitp 2 mask) (ash 1 4) 0)
                    (if (logbitp 3 mask) (ash 1 5) 0)
                    (ash (logand index #xF) 6))))
    (declare (type (unsigned-byte 32) cs))
    (with-nvn-emit-batch (cb 8)
      (put-inc +nvn-sub-3d+ (mxr :3d set-color-clear-value 0) 4)
      (put (nr32 color-addr))
      (put (nr32 (+ color-addr 4)))
      (put (nr32 (+ color-addr 8)))
      (put (nr32 (+ color-addr 12)))
      (put-imm +nvn-sub-3d+ (mxr :3d set-clear-surface-control)
               (mxw :3d set-clear-surface-control (use-scissor0 true)))
      (put-1 +nvn-sub-3d+ (mxr :3d clear-surface) cs)))
  nil)

(defun nvn-cmd-clear-depth-stencil (cb depth-bits depth-mask stencil-value stencil-mask)
  "clear depth (IEEE f32 bits DEPTH-BITS when DEPTH-MASK /= 0) and stencil (when STENCIL-MASK /= 0)"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) depth-bits depth-mask stencil-value stencil-mask))
  (let ((cs (logior (if (/= depth-mask 0) 1 0)
                    (if (/= stencil-mask 0) 2 0))))
    (declare (type (unsigned-byte 32) cs))
    (with-nvn-emit-batch (cb 6)
      (put-1 +nvn-sub-3d+ (mxr :3d set-z-clear-value) depth-bits)
      (put-imm +nvn-sub-3d+ (mxr :3d set-stencil-clear-value) (logand stencil-value #xFF))
      (put-imm +nvn-sub-3d+ (mxr :3d set-clear-surface-control)
               (mxw :3d set-clear-surface-control (use-scissor0 true)))
      (put-1 +nvn-sub-3d+ (mxr :3d clear-surface) cs)))
  nil)

;;; ---- compute dispatch (QMD 1.7 on GM20B, QMD 3.0 on GA10F) -------------------------------------------------

(defun nvn-qmd-set-cb (qmd i addr size)
  "enable QMD constant buffer slot I at ADDR of SIZE bytes (QMD 1.7 on GM20B, QMD 3.0 shifted4 on GA10F)"
  (declare (type (unsigned-byte 64) qmd addr size) (type (unsigned-byte 32) i))
  (nv-gpu-wait-idle)
  (mx-write32-cpu (+ qmd 80) (logior (mx-read32 (+ qmd 80)) (ash 1 i)))
  (mx-model-case
   (:ga10f
    (mx-write32-cpu (+ qmd (* 4 (+ 32 (* 2 i)))) (ldb (byte 32 0) addr))
    (mx-write32-cpu (+ qmd (* 4 (+ 33 (* 2 i))))
                (logior (ldb (byte 17 32) addr) (ash (ash (min (+ size 15) #x1FFF0) -4) 19))))
   (t
    (mx-write32-cpu (+ qmd (* 4 (+ 29 (* 2 i)))) (ldb (byte 32 0) addr))
    (mx-write32-cpu (+ qmd (* 4 (+ 30 (* 2 i))))
                (logior (ldb (byte 8 32) addr) (ash (min size #x1FFFF) 15)))))
  nil)

(defun nvn-build-compute-qmd (cb code gx gy gz)
  "allocate and populate a 256-byte compute QMD in scratch for CB's bound compute program CODE and grid (GX, GY, GZ)"
  (declare (type (unsigned-byte 64) cb code) (type (unsigned-byte 32) gx gy gz))
  (nv-gpu-wait-idle)
  (let* ((qmd (nvn-scratch-alloc 256))
         (bxy (nr32 (+ cb +cb-comp-bx+)))
         (bzs (nr32 (+ cb +cb-comp-bz+)))
         (bx (max 1 (ldb (byte 16 0) bxy)))
         (by (max 1 (ldb (byte 16 16) bxy)))
         (bz (max 1 (ldb (byte 16 0) bzs)))
         (sh (ldb (byte 16 16) bzs)))
    (declare (type (unsigned-byte 64) qmd) (type (unsigned-byte 32) bxy bzs bx by bz sh))
    (nw64 (+ cb +cb-qmd-gpu+) qmd)
    ;; zero 64 QMD words
    (dotimes (k 64) (mx-write32-cpu (+ qmd (* 4 k)) 0))
    ;; populate program address, grid, block, and shared memory using the model's QMD field layout
    (mx-model-case
     (:ga10f
      (mx-write32-cpu (+ qmd (* 4 (mxq-word program-address-lower))) (ldb (byte 32 0) code))
      (mx-write32-cpu (+ qmd (* 4 (mxq-word program-address-upper)))
                  (mxq-with program-address-upper (ldb (byte 17 32) code)
                            (mx-read32 (+ qmd (* 4 (mxq-word program-address-upper)))))))
     (t
      (mx-write32-cpu (+ qmd (* 4 (mxq-word program-offset))) (ldb (byte 32 0) code))))
    (mx-write32-cpu (+ qmd (* 4 (mxq-word cta-raster-width)))
                (mxq-with cta-raster-width gx (mx-read32 (+ qmd (* 4 (mxq-word cta-raster-width))))))
    (mx-write32-cpu (+ qmd (* 4 (mxq-word cta-raster-height)))
                (mxq-with cta-raster-height gy (mx-read32 (+ qmd (* 4 (mxq-word cta-raster-height))))))
    (mx-write32-cpu (+ qmd (* 4 (mxq-word cta-raster-depth)))
                (mxq-with cta-raster-depth gz (mx-read32 (+ qmd (* 4 (mxq-word cta-raster-depth))))))
    (mx-write32-cpu (+ qmd (* 4 (mxq-word cta-thread-dimension0)))
                (mxq-with cta-thread-dimension0 bx (mx-read32 (+ qmd (* 4 (mxq-word cta-thread-dimension0))))))
    (mx-write32-cpu (+ qmd (* 4 (mxq-word cta-thread-dimension1)))
                (mxq-with cta-thread-dimension1 by (mx-read32 (+ qmd (* 4 (mxq-word cta-thread-dimension1))))))
    (mx-write32-cpu (+ qmd (* 4 (mxq-word cta-thread-dimension2)))
                (mxq-with cta-thread-dimension2 bz (mx-read32 (+ qmd (* 4 (mxq-word cta-thread-dimension2))))))
    (mx-write32-cpu (+ qmd (* 4 (mxq-word shared-memory-size)))
                (mxq-with shared-memory-size sh (mx-read32 (+ qmd (* 4 (mxq-word shared-memory-size))))))
    ;; bind compute driver banks (0: storage/UBO/grid, 1: program constants, 2: handles) and compute UBOs (slots 3..7)
    (nvn-qmd-set-cb qmd 0 (nvn-bank-gpu +nvn-stage-compute+ 0) +bank0-bytes+)
    (let ((ca (nvn-comp-cb-addr cb))
          (cs (nvn-comp-cb-size cb)))
      (declare (type (unsigned-byte 64) ca cs))
      (when (and (/= ca 0) (> cs 0))
        (nvn-qmd-set-cb qmd 1 ca cs)))
    (nvn-qmd-set-cb qmd 2 (nvn-bank-gpu +nvn-stage-compute+ 2) +bank2-bytes+)
    (dotimes (u +nvn-comp-ubo-slots+)
      (let ((ua (nvn-comp-ubo-addr cb u))
            (us (nvn-comp-ubo-size cb u)))
        (declare (type (unsigned-byte 64) ua us))
        (when (and (/= ua 0) (> us 0))
          (nvn-qmd-set-cb qmd (+ 3 u) ua us))))
    qmd))

(defun nvn-emit-comp-ubo-words (cb)
  "emit 20 constant-buffer words for compute UBO descriptors 0..4 at bank 0 +0x210"
  (declare (type (unsigned-byte 64) cb))
  (dotimes (u +nvn-comp-ubo-slots+)
    (let ((ua (nvn-comp-ubo-addr cb u))
          (us (nvn-comp-ubo-size cb u)))
      (declare (type (unsigned-byte 64) ua us))
      (if (and (/= ua 0) (> us 0))
          (progn
            (nvn-emit-word cb (ldb (byte 32 0) ua))
            (nvn-emit-word cb (ldb (byte 32 32) ua))
            (nvn-emit-word cb (wrap 32 us))
            (nvn-emit-word cb 0))
          (dotimes (k 4) (nvn-emit-word cb 0)))))
  nil)

(defun nvn-emit-comp-c0-rec (cb)
  "on GA10F, emit a +NVN-IND-C0-REC+ control record when CB has an Ounce 0xC9 kind-1 c[0] record (UNVERIFIED)"
  (declare (type (unsigned-byte 64) cb) (ignorable cb))
  (mx-model-case
   (:ga10f
    (if (= (nvn-comp-c0-byte cb 0) 1)
        (let ((rec-gpu (nvn-scratch-alloc 256))
              (dst-gpu (nvn-scratch-alloc #x900)))
          (declare (type (unsigned-byte 64) rec-gpu dst-gpu))
          (dotimes (w 5)
            (let* ((b0 (the (unsigned-byte 32) (nvn-comp-c0-byte cb (+ (* 4 w) 0))))
                   (b1 (the (unsigned-byte 32) (nvn-comp-c0-byte cb (+ (* 4 w) 1))))
                   (b2 (the (unsigned-byte 32) (nvn-comp-c0-byte cb (+ (* 4 w) 2))))
                   (b3 (the (unsigned-byte 32) (nvn-comp-c0-byte cb (+ (* 4 w) 3)))))
              (declare (type (unsigned-byte 32) b0 b1 b2 b3))
              (nv-gpu-wait-idle)
              (mx-write32-cpu (+ rec-gpu (* 4 w))
                          (logior b0 (ash b1 8) (ash b2 16) (ash b3 24)))))
          (setq *nvn-c0-active* 1)
          (nvn-ctl-write-ind cb +nvn-ind-c0-rec+ 1 0 rec-gpu dst-gpu 0 0 0))
        (when (= *nvn-c0-active* 1)
          (nvn-ctl-write-ind cb +nvn-ind-c0-rec+ 0 0 0 0 0 0 0))))
   (t nil))
  nil)

(defun nvn-cmd-dispatch-compute (cb gx gy gz)
  "build a Maxwell/Ampere compute QMD in scratch memory, update bank 0 grid/UBOs, and emit SEND_PCAS_A + SCHEDULE"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) gx gy gz))
  (when (and (> gx 0) (< gx #x80000000) (> gy 0) (< gy #x80000000) (> gz 0) (< gz #x80000000))
    (let ((code (nr64 (+ cb +cb-comp-code+))))
      (declare (type (unsigned-byte 64) code))
      (if (= code 0)
          (when (nvn-refuse 12)
            (say 0 "nvn: DispatchCompute with no compute program bound (code address 0): skipped"))
          (let ((qmd (nvn-build-compute-qmd cb code gx gy gz)))
            (declare (type (unsigned-byte 64) qmd))
            ;; write gl_NumWorkGroups (+0x200) and UBO descriptor table (+0x210) into compute bank 0
            (nvn-emit-bank-select cb +nvn-stage-compute+ 0 #x200)
            (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d load-constant-buffer 0) 24)
            (nvn-emit-word cb gx)
            (nvn-emit-word cb gy)
            (nvn-emit-word cb gz)
            (nvn-emit-word cb 0)
            (nvn-emit-comp-ubo-words cb)
            (nvn-emit-comp-c0-rec cb)
            (mx-model-case
             (:ga10f nil)
             (t
              (nvn-emit-addr cb +nvn-sub-compute+ (mxr :compute set-program-region-a)
                             (logand code (lognot #xFFFFFFFF)))))
            ;; emit SET_BINDLESS_TEXTURE (bank 2), SEND_PCAS_A (qmd >> 8) and schedule launch
            (nvn-emit-imm cb +nvn-sub-compute+ (mxr :compute set-bindless-texture) 2)
            (nvn-emit-1 cb +nvn-sub-compute+ (mxr :compute send-pcas-a) (wrap 32 (ash qmd -8)))
            (mx-model-case
             (:ga10f
              (nvn-emit-imm cb +nvn-sub-compute+ (mxr :compute send-signaling-pcas2-b)
                            (mxv :compute send-signaling-pcas2-b pcas-action schedule)))
             (t
              (nvn-emit-imm cb +nvn-sub-compute+ (mxr :compute send-signaling-pcas-b)
                            (mxw :compute send-signaling-pcas-b (invalidate true) (schedule true)))))))))
  nil)

(defun nvn-cmd-dispatch-compute-indirect (cb ind)
  "capture CB's compute program/UBOs in a scratch QMD and queue a +NVN-CTL-IND+ compute record reading IND"
  (declare (type (unsigned-byte 64) cb ind))
  (let ((code (nr64 (+ cb +cb-comp-code+))))
    (declare (type (unsigned-byte 64) code))
    (if (= code 0)
        (when (nvn-refuse 12)
          (say 0 "nvn: DispatchComputeIndirect with no compute program bound (code address 0): skipped"))
        (when (/= ind 0)
          (let ((qmd (nvn-build-compute-qmd cb code 1 1 1)))
            (declare (type (unsigned-byte 64) qmd))
            (nvn-emit-bank-select cb +nvn-stage-compute+ 0 #x210)
            (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d load-constant-buffer 0) 20)
            (nvn-emit-comp-ubo-words cb)
            (nvn-emit-comp-c0-rec cb)
            (nvn-ctl-write-ind cb +nvn-ind-compute+ 0 0 ind qmd code 1 0)))))
  nil)
