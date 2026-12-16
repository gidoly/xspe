;;;; cmdbind.lisp - the command buffer's binds of handles and buffers, written as Maxwell 3D methods.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/gpu/nvn/nvn_cmd.c and nvn_draw.c ([SCARLETNX]).
;;;;
;;;; A texture, image or sampler bind writes its handles (8 bytes each) into
;;;; bank 2 of its stage (bank.lisp), at the slot's place: combined textures
;;;; from 0x20, separate textures from 0x168, images from 0x120, separate
;;;; samplers from 0x568. A storage buffer bind writes its descriptor
;;;; {address, size} into bank 0. ScarletNX replays the same writes into its
;;;; copies of the banks. A place past the bank's end is said once and not
;;;; written, as ScarletNX does.
;;;;
;;;; A bind of more than 32 handles, or of a negative count, is said once and
;;;; has no effect, as in ScarletNX. A deferred bind reads its handles or
;;;; ranges as it is recorded: the GPU of the console reads them as it runs
;;;; the command (ScarletNX reads them as it replays), which this layer does
;;;; not describe yet (said once). A bind to the compute stage writes the
;;;; compute stage's banks, which DispatchCompute does not bind in its QMD yet
;;;; (said once).
;;;;
;;;; The uniform buffers' and vertex buffers' lists are the single binds of
;;;; state.lisp in a row. A transform feedback buffer is the 3D engine's
;;;; stream out buffer: its enable, address and size.

(in-package :sys.nx.nvn)

(defun nvn-bind-stage-ok (stage)
  "1 when STAGE is an NVNshaderStage (0 to 5), else 0 (said once)"
  (declare (type (signed-byte 32) stage))
  (if (and (>= stage 0) (<= stage 5))
      1
      (progn
        (when (nvn-refuse 40)
          (say 0 "nvn: a bind to shader stage " (udec (wrap 32 stage)) ", which is not 0 to 5: not written"))
        0)))

(defun nvn-bind-said (stage deferred)
  "say once that a deferred bind reads its handles as recorded"
  (declare (type (signed-byte 32) stage) (type (unsigned-byte 32) deferred) (ignore stage))
  (when (and (= deferred 1) (nvn-say-once 41))
    (say 0 "nvn: a deferred bind reads its handles or buffer ranges as it is recorded, not as the GPU runs it"))
  nil)

(defun nvn-handles-fit (base first n)
  "how many of N handles starting at FIRST fit inside bank 2 from byte offset BASE; refuses 43 if truncated"
  (declare (type (unsigned-byte 32) base n) (type (signed-byte 32) first))
  (let* ((at (+ base (* 8 first)))
         (fit (if (or (< first 0) (> (+ at 8) +bank2-bytes+)) 0 (min n (floor (- +bank2-bytes+ at) 8)))))
    (declare (type (signed-byte 64) at) (type (unsigned-byte 32) fit))
    (when (and (< fit n) (nvn-refuse 43))
      (say 0 "nvn: a handle bound past the driver bank's " (udec +bank2-bytes+) " bytes (slot "
           (udec (wrap 32 (+ first fit))) "): not written"))
    fit))

(defun nvn-emit-bank-handles (cb stage base first n handles)
  "write N handles (8 bytes each, from guest memory at HANDLES) to bank 2 of STAGE at BASE + 8 * FIRST"
  (declare (type (unsigned-byte 64) cb handles) (type (unsigned-byte 32) stage base n) (type (signed-byte 32) first))
  (let ((fit (nvn-handles-fit base first n)))
    (declare (type (unsigned-byte 32) fit))
    (when (> fit 0)
      (let ((at (+ base (* 8 first))))
        (declare (type (signed-byte 64) at))
        (nvn-emit-bank-select cb stage 2 (wrap 32 at)))
      (let ((done 0) (words (* 2 fit)))
        (declare (type (unsigned-byte 32) done words))
        (loop while (< done words)
              do (let ((chunk (min 16 (- words done))))
                   (declare (type (unsigned-byte 32) chunk))
                   (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d load-constant-buffer 0) chunk)
                   (dotimes (i chunk)
                     (nvn-emit-word cb (nr32 (+ handles (* 4 (+ done i))))))
                   (setq done (+ done chunk)))))))
  nil)

(defun nvn-cmd-bind-handles (cb stage base first n handles deferred)
  "bind N handles from HANDLES to slots FIRST.. of the table at BASE in bank 2 of STAGE"
  (declare (type (unsigned-byte 64) cb handles) (type (signed-byte 32) stage first n)
           (type (unsigned-byte 32) base deferred))
  (cond ((or (< n 0) (> n 32))
         (when (nvn-refuse 44)
           (say 0 "nvn: a bind of " (udec (wrap 32 n)) " handles, not 0 to 32: not written")))
        ((and (> n 0) (/= handles 0) (= (nvn-bind-stage-ok stage) 1))
         (if (= deferred 1)
             (let ((fit (nvn-handles-fit base first (wrap 32 n))))
               (declare (type (unsigned-byte 32) fit))
               (when (> fit 0)
                 (nvn-ctl-write-ind cb +nvn-ind-bind-handles+ (wrap 32 stage) 0 handles 0 0 fit
                                    (logior (logand base #xFFFF) (ash (logand (wrap 32 first) #xFFFF) 16)))))
             (nvn-emit-bank-handles cb (wrap 32 stage) base first (wrap 32 n) handles))))
  nil)

(defun nvn-cmd-bind-handle (cb stage base slot handle)
  "bind one HANDLE to SLOT of the table at BASE in bank 2 of STAGE"
  (declare (type (unsigned-byte 64) cb handle) (type (signed-byte 32) stage slot) (type (unsigned-byte 32) base))
  (when (= (nvn-bind-stage-ok stage) 1)
    (nvn-bind-said stage 0)
    (let ((at (+ base (* 8 slot))))
      (declare (type (signed-byte 64) at))
      (if (or (< slot 0) (> (+ at 8) +bank2-bytes+))
          (when (nvn-refuse 43)
            (say 0 "nvn: a handle bound past the driver bank's " (udec +bank2-bytes+) " bytes (slot "
                 (udec (wrap 32 slot)) "): not written"))
          (progn
            (nvn-emit-bank-select cb (wrap 32 stage) 2 (wrap 32 at))
            (nvn-emit-2 cb +nvn-sub-3d+ (mxr :3d load-constant-buffer 0)
                        (ldb (byte 32 0) handle) (ldb (byte 32 32) handle))))))
  nil)

(defun nvn-cmd-bind-storage-buffer (cb stage index address size)
  "write storage buffer INDEX's descriptor {ADDRESS, SIZE} into bank 0 of STAGE"
  (declare (type (unsigned-byte 64) cb address size) (type (signed-byte 32) stage index))
  (when (and (= (nvn-bind-stage-ok stage) 1) (>= index 0) (< index 16))
    (nvn-bind-said stage 0)
    (nvn-emit-bank-select cb (wrap 32 stage) 0 (wrap 32 (+ (nvn-bank-ssbo (wrap 32 stage)) (* 16 index))))
    (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d load-constant-buffer 0) 3)
    (nvn-emit-word cb (ldb (byte 32 0) address))
    (nvn-emit-word cb (ldb (byte 32 32) address))
    (nvn-emit-word cb (ldb (byte 32 0) size)))
  nil)

(defun nvn-cmd-bind-storage-buffers (cb stage first n ranges deferred)
  "bind N NVNbufferRanges {address, size} (16 bytes each) from RANGES as storage buffers FIRST.."
  (declare (type (unsigned-byte 64) cb ranges) (type (signed-byte 32) stage first n) (type (unsigned-byte 32) deferred))
  (when (and (> n 0) (/= ranges 0) (= (nvn-bind-stage-ok stage) 1))
    (if (= deferred 1)
        (nvn-ctl-write-ind cb +nvn-ind-bind-ssbo+ (wrap 32 stage) 0 ranges 0 0 (wrap 32 n) (wrap 32 first))
        (dotimes (i n)
          (nvn-cmd-bind-storage-buffer cb stage (+ first i) (nr64 (+ ranges (* 16 i))) (nr64 (+ ranges (* 16 i) 8))))))
  nil)

(defun nvn-cmd-bind-uniform-buffers (cb stage first n ranges deferred)
  "bind N NVNbufferRanges from RANGES as uniform buffers FIRST..; deferred graphics binds read at submit time"
  (declare (type (unsigned-byte 64) cb ranges) (type (signed-byte 32) stage first n) (type (unsigned-byte 32) deferred))
  (when (and (>= first 0) (> n 0) (/= ranges 0) (= (nvn-bind-stage-ok stage) 1))
    (if (and (= deferred 1) (/= stage +nvn-stage-compute+))
        (nvn-ctl-write-ind cb +nvn-ind-bind-ubo+ (wrap 32 stage) 0 ranges 0 0 (wrap 32 n) (wrap 32 first))
        (progn
          (when (= deferred 1) (nvn-bind-said stage 1))
          (dotimes (i n)
            (nvn-cmd-bind-uniform-buffer cb (wrap 32 stage) (wrap 32 (+ first i))
                                         (nr64 (+ ranges (* 16 i))) (nr64 (+ ranges (* 16 i) 8)))))))
  nil)

(defun nvn-cmd-bind-vertex-buffers (cb first n ranges)
  "bind N NVNbufferRanges from RANGES as vertex buffers FIRST..; a range outside 0 to 15 is said once, not bound"
  (declare (type (unsigned-byte 64) cb ranges) (type (signed-byte 32) first n))
  (if (or (< n 0) (< first 0) (> (+ first n) 16))
      (when (nvn-refuse 45)
        (say 0 "nvn: BindVertexBuffers of " (udec (wrap 32 n)) " from " (udec (wrap 32 first))
             ", past the 16 streams: not bound"))
      (when (and (> n 0) (/= ranges 0))
        (dotimes (i n)
          (nvn-cmd-bind-vertex-buffer cb (wrap 32 (+ first i)) (nr64 (+ ranges (* 16 i))) (nr64 (+ ranges (* 16 i) 8))))))
  nil)

(defun nvn-cmd-bind-transform-feedback-buffer (cb index address size)
  "stream out buffer INDEX (0 to 3): on with a non-zero ADDRESS, its address and its SIZE in bytes"
  (declare (type (unsigned-byte 64) cb address size) (type (signed-byte 32) index))
  (if (or (< index 0) (> index 3))
      (when (nvn-refuse 46)
        (say 0 "nvn: transform feedback buffer " (udec (wrap 32 index)) ", not 0 to 3: not bound"))
      (progn
        (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-stream-out-buffer-enable index) 4)
        (nvn-emit-word cb (if (= address 0) 0 1))
        (nvn-emit-word cb (ldb (byte 8 32) address))
        (nvn-emit-word cb (ldb (byte 32 0) address))
        (nvn-emit-word cb (wrap 32 (min size #x7FFFFFFF)))))
  nil)

(defun nvn-cmd-bind-transform-feedback-buffers (cb first n ranges)
  (declare (type (unsigned-byte 64) cb ranges) (type (signed-byte 32) first n))
  (when (and (> n 0) (/= ranges 0))
    (dotimes (i n)
      (nvn-cmd-bind-transform-feedback-buffer cb (+ first i) (nr64 (+ ranges (* 16 i))) (nr64 (+ ranges (* 16 i) 8)))))
  nil)

;;; ---- the hooks ------------------------------------------------------------------------------------------------

(defhook nvn-command-buffer-bind-texture "nvnCommandBufferBindTexture"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (slot :i32) (h :u64))
  (nvn-cmd-bind-handle cb stage +bank2-tex+ slot h))
(defhook nvn-command-buffer-bind-textures "nvnCommandBufferBindTextures"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (first :i32) (n :i32) (hs :addr))
  (nvn-cmd-bind-handles cb stage +bank2-tex+ first n hs 0))
(defhook nvn-command-buffer-bind-textures-deferred "nvnCommandBufferBindTexturesDeferred"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (first :i32) (n :i32) (hs :addr))
  (nvn-cmd-bind-handles cb stage +bank2-tex+ first n hs 1))
(defhook nvn-command-buffer-bind-separate-texture "nvnCommandBufferBindSeparateTexture"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (slot :i32) (h :u64))
  (nvn-cmd-bind-handle cb stage +bank2-septex+ slot h))
(defhook nvn-command-buffer-bind-separate-textures "nvnCommandBufferBindSeparateTextures"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (first :i32) (n :i32) (hs :addr))
  (nvn-cmd-bind-handles cb stage +bank2-septex+ first n hs 0))
(defhook nvn-command-buffer-bind-separate-textures-deferred "nvnCommandBufferBindSeparateTexturesDeferred"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (first :i32) (n :i32) (hs :addr))
  (nvn-cmd-bind-handles cb stage +bank2-septex+ first n hs 1))
(defhook nvn-command-buffer-bind-separate-sampler "nvnCommandBufferBindSeparateSampler"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (slot :i32) (h :u64))
  (nvn-cmd-bind-handle cb stage +bank2-samp+ slot h))
(defhook nvn-command-buffer-bind-separate-samplers "nvnCommandBufferBindSeparateSamplers"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (first :i32) (n :i32) (hs :addr))
  (nvn-cmd-bind-handles cb stage +bank2-samp+ first n hs 0))
(defhook nvn-command-buffer-bind-separate-samplers-deferred "nvnCommandBufferBindSeparateSamplersDeferred"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (first :i32) (n :i32) (hs :addr))
  (nvn-cmd-bind-handles cb stage +bank2-samp+ first n hs 1))
(defhook nvn-command-buffer-bind-image "nvnCommandBufferBindImage"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (slot :i32) (h :u64))
  (nvn-cmd-bind-handle cb stage +bank2-img+ slot h))
(defhook nvn-command-buffer-bind-images "nvnCommandBufferBindImages"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (first :i32) (n :i32) (hs :addr))
  (nvn-cmd-bind-handles cb stage +bank2-img+ first n hs 0))
(defhook nvn-command-buffer-bind-images-deferred "nvnCommandBufferBindImagesDeferred"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (first :i32) (n :i32) (hs :addr))
  (nvn-cmd-bind-handles cb stage +bank2-img+ first n hs 1))
(defhook nvn-command-buffer-bind-storage-buffer "nvnCommandBufferBindStorageBuffer"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (index :i32) (addr :u64) (sz :usize))
  (nvn-cmd-bind-storage-buffer cb stage index addr sz))
(defhook nvn-command-buffer-bind-storage-buffers "nvnCommandBufferBindStorageBuffers"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (first :i32) (n :i32) (ranges :addr))
  (nvn-cmd-bind-storage-buffers cb stage first n ranges 0))
(defhook nvn-command-buffer-bind-storage-buffers-deferred "nvnCommandBufferBindStorageBuffersDeferred"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (first :i32) (n :i32) (ranges :addr))
  (nvn-cmd-bind-storage-buffers cb stage first n ranges 1))
(defhook nvn-command-buffer-bind-uniform-buffers "nvnCommandBufferBindUniformBuffers"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (first :i32) (n :i32) (ranges :addr))
  (nvn-cmd-bind-uniform-buffers cb stage first n ranges 0))
(defhook nvn-command-buffer-bind-uniform-buffers-deferred "nvnCommandBufferBindUniformBuffersDeferred"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (first :i32) (n :i32) (ranges :addr))
  (nvn-cmd-bind-uniform-buffers cb stage first n ranges 1))
(defhook nvn-command-buffer-bind-vertex-buffers "nvnCommandBufferBindVertexBuffers"
  :family command-buffer :ret :void :args ((cb :addr) (first :i32) (n :i32) (ranges :addr))
  (nvn-cmd-bind-vertex-buffers cb first n ranges))
(defhook nvn-command-buffer-bind-transform-feedback-buffer "nvnCommandBufferBindTransformFeedbackBuffer"
  :family command-buffer :ret :void :args ((cb :addr) (index :i32) (addr :u64) (sz :usize))
  (nvn-cmd-bind-transform-feedback-buffer cb index addr sz))
(defhook nvn-command-buffer-bind-transform-feedback-buffers "nvnCommandBufferBindTransformFeedbackBuffers"
  :family command-buffer :ret :void :args ((cb :addr) (first :i32) (n :i32) (ranges :addr))
  (nvn-cmd-bind-transform-feedback-buffers cb first n ranges))
