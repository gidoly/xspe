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
        (strongly (machine)
          (when (nvn-refuse 40)
            (say 0 "nvn: a bind to shader stage " (udec (wrap 32 stage)) ", which is not 0 to 5: not written")))
        0)))

(defun nvn-handles-fit (base first n)
  "how many of N handles starting at FIRST fit inside bank 2 from byte offset BASE; refuses 43 if truncated"
  (declare (type (unsigned-byte 32) base n) (type (signed-byte 32) first))
  (let* ((at (+ base (* 8 first)))
         (fit (if (or (< first 0) (> (+ at 8) +bank2-bytes+)) 0 (min n (floor (- +bank2-bytes+ at) 8)))))
    (declare (type (signed-byte 64) at) (type (unsigned-byte 32) fit))
    (when (< fit n)
      (strongly (machine)
        (when (nvn-refuse 43)
          (say 0 "nvn: a handle bound past the driver bank's " (udec +bank2-bytes+) " bytes (slot "
               (udec (wrap 32 (+ first fit))) "): not written"))))
    fit))

(defun nvn-emit-bank-handles (cb stage base first n handles)
  "write N handles (8 bytes each, from guest memory at HANDLES) to bank 2 of STAGE at BASE + 8 * FIRST"
  (declare (type (unsigned-byte 64) cb handles) (type (unsigned-byte 32) stage base n) (type (signed-byte 32) first))
  (let ((fit (nvn-handles-fit base first n)))
    (declare (type (unsigned-byte 32) fit))
    (when (> fit 0)
      (let* ((at (wrap 32 (+ base (* 8 first))))
             (words (* 2 fit))
             (chunks (ash (+ words 15) -4))
             (total (+ 5 chunks words))
             (gva (nvn-bank-gpu stage 2)))
        (declare (type (unsigned-byte 32) at words chunks total) (type (unsigned-byte 64) gva))
        (with-nvn-emit-batch (cb total)
          (put-inc +nvn-sub-3d+ (mxr :3d set-constant-buffer-selector-a) 4)
          (put +bank2-bytes+)
          (put (ldb (byte 8 32) gva))
          (put (ldb (byte 32 0) gva))
          (put at)
          (let ((done 0))
            (declare (type (unsigned-byte 32) done))
            (loop while (< done words)
                  do (let ((chunk (min 16 (- words done))))
                       (declare (type (unsigned-byte 32) chunk))
                       (put-inc +nvn-sub-3d+ (mxr :3d load-constant-buffer 0) chunk)
                       (dotimes (i chunk)
                         (put (nr32 (+ handles (* 4 (+ done i))))))
                       (setq done (+ done chunk)))))))))
  nil)

(defun nvn-cmd-bind-handles (cb stage base first n handles deferred)
  "bind N handles from HANDLES to slots FIRST.. of the table at BASE in bank 2 of STAGE"
  (declare (type (unsigned-byte 64) cb handles) (type (signed-byte 32) stage first n)
           (type (unsigned-byte 32) base deferred))
  (cond ((or (< n 0) (> n 32))
         (strongly (machine)
           (when (nvn-refuse 44)
             (say 0 "nvn: a bind of " (udec (wrap 32 n)) " handles, not 0 to 32: not written"))))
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
    (let ((at (+ base (* 8 slot))))
      (declare (type (signed-byte 64) at))
      (if (or (< slot 0) (> (+ at 8) +bank2-bytes+))
          (strongly (machine)
            (when (nvn-refuse 43)
              (say 0 "nvn: a handle bound past the driver bank's " (udec +bank2-bytes+) " bytes (slot "
                   (udec (wrap 32 slot)) "): not written")))
          (let ((gva (nvn-bank-gpu (wrap 32 stage) 2)))
            (declare (type (unsigned-byte 64) gva))
            (with-nvn-emit-batch (cb 8)
              (put-inc +nvn-sub-3d+ (mxr :3d set-constant-buffer-selector-a) 4)
              (put +bank2-bytes+)
              (put (ldb (byte 8 32) gva))
              (put (ldb (byte 32 0) gva))
              (put (wrap 32 at))
              (put-2 +nvn-sub-3d+ (mxr :3d load-constant-buffer 0)
                     (ldb (byte 32 0) handle) (ldb (byte 32 32) handle)))))))
  nil)

(defun nvn-cmd-bind-storage-buffer (cb stage index address size)
  "write storage buffer INDEX's descriptor {ADDRESS, SIZE} into bank 0 of STAGE"
  (declare (type (unsigned-byte 64) cb address size) (type (signed-byte 32) stage index))
  (when (and (= (nvn-bind-stage-ok stage) 1) (>= index 0) (< index 16))
    (let* ((st (wrap 32 stage))
           (gva (nvn-bank-gpu st 0))
           (off (wrap 32 (+ (nvn-bank-ssbo st) (* 16 index)))))
      (declare (type (unsigned-byte 32) st off) (type (unsigned-byte 64) gva))
      (with-nvn-emit-batch (cb 9)
        (put-inc +nvn-sub-3d+ (mxr :3d set-constant-buffer-selector-a) 4)
        (put +bank0-select+)
        (put (ldb (byte 8 32) gva))
        (put (ldb (byte 32 0) gva))
        (put off)
        (put-inc +nvn-sub-3d+ (mxr :3d load-constant-buffer 0) 3)
        (put (ldb (byte 32 0) address))
        (put (ldb (byte 32 32) address))
        (put (ldb (byte 32 0) size)))))
  nil)

(defun nvn-cmd-bind-storage-buffers (cb stage first n ranges deferred)
  "bind N NVNbufferRanges {address, size} (16 bytes each) from RANGES as storage buffers FIRST.."
  (declare (type (unsigned-byte 64) cb ranges) (type (signed-byte 32) stage first n) (type (unsigned-byte 32) deferred))
  (when (and (> n 0) (/= ranges 0) (= (nvn-bind-stage-ok stage) 1))
    (if (= deferred 1)
        (nvn-ctl-write-ind cb +nvn-ind-bind-ssbo+ (wrap 32 stage) 0 ranges 0 0 (wrap 32 n) (wrap 32 first))
        (let* ((st (wrap 32 stage))
               (gva (nvn-bank-gpu st 0))
               (ssbo-base (nvn-bank-ssbo st))
               (max-w (* 9 (min (wrap 32 n) 16))))
          (declare (type (unsigned-byte 32) st ssbo-base max-w) (type (unsigned-byte 64) gva))
          (with-nvn-emit-batch (cb max-w)
            (dotimes (i n)
              (let ((idx (+ first i)))
                (declare (type (signed-byte 32) idx))
                (when (and (>= idx 0) (< idx 16))
                  (let ((addr (nr64 (+ ranges (* 16 i))))
                        (sz (nr64 (+ ranges (* 16 i) 8))))
                    (declare (type (unsigned-byte 64) addr sz))
                    (put-inc +nvn-sub-3d+ (mxr :3d set-constant-buffer-selector-a) 4)
                    (put +bank0-select+)
                    (put (ldb (byte 8 32) gva))
                    (put (ldb (byte 32 0) gva))
                    (put (wrap 32 (+ ssbo-base (* 16 idx))))
                    (put-inc +nvn-sub-3d+ (mxr :3d load-constant-buffer 0) 3)
                    (put (ldb (byte 32 0) addr))
                    (put (ldb (byte 32 32) addr))
                    (put (ldb (byte 32 0) sz))))))))))
  nil)

(defun nvn-cmd-bind-uniform-buffers (cb stage first n ranges deferred)
  "bind N NVNbufferRanges from RANGES as uniform buffers FIRST..; deferred binds read at submit time"
  (declare (type (unsigned-byte 64) cb ranges) (type (signed-byte 32) stage first n) (type (unsigned-byte 32) deferred))
  (when (and (>= first 0) (> n 0) (/= ranges 0) (= (nvn-bind-stage-ok stage) 1))
    (if (= deferred 1)
        (nvn-ctl-write-ind cb +nvn-ind-bind-ubo+ (wrap 32 stage) 0 ranges cb 0 (wrap 32 n) (wrap 32 first))
        (let ((st (wrap 32 stage)))
          (declare (type (unsigned-byte 32) st))
          (if (= st +nvn-stage-compute+)
              (dotimes (i n)
                (nvn-cmd-bind-uniform-buffer cb st (wrap 32 (+ first i))
                                             (nr64 (+ ranges (* 16 i))) (nr64 (+ ranges (* 16 i) 8))))
              (let ((grp (nvn-mx-cb-group st)))
                (declare (type (unsigned-byte 32) grp))
                (when (and (< grp 5) (< first 15))
                  (let* ((cnt (min (wrap 32 n) (wrap 32 (- 15 first))))
                         (max-w (* 5 cnt)))
                    (declare (type (unsigned-byte 32) cnt max-w))
                    (with-nvn-emit-batch (cb max-w)
                      (dotimes (i cnt)
                        (let ((slot (+ 3 (wrap 32 first) i))
                              (addr (nr64 (+ ranges (* 16 i))))
                              (sz (nr64 (+ ranges (* 16 i) 8))))
                          (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) addr sz))
                          (if (> sz 0)
                              (let ((aligned (logand (+ (wrap 32 sz) 255) (lognot 255))))
                                (declare (type (unsigned-byte 32) aligned))
                                (put-inc +nvn-sub-3d+ (mxr :3d set-constant-buffer-selector-a) 3)
                                (put aligned)
                                (put (ldb (byte 8 32) addr))
                                (put (ldb (byte 32 0) addr))
                                (put-imm +nvn-sub-3d+ (mxr :3d bind-group-constant-buffer grp)
                                         (logior 1 (ash slot 4))))
                              (put-imm +nvn-sub-3d+ (mxr :3d bind-group-constant-buffer grp)
                                       (ash slot 4)))))))))))))
  nil)

(defun nvn-cmd-bind-vertex-buffers (cb first n ranges)
  "bind N NVNbufferRanges from RANGES as vertex buffers FIRST..; a range outside 0 to 15 is said once, not bound"
  (declare (type (unsigned-byte 64) cb ranges) (type (signed-byte 32) first n))
  (if (or (< n 0) (< first 0) (> (+ first n) 16))
      (strongly (machine)
        (when (nvn-refuse 45)
          (say 0 "nvn: BindVertexBuffers of " (udec (wrap 32 n)) " from " (udec (wrap 32 first))
               ", past the 16 streams: not bound")))
      (when (and (> n 0) (/= ranges 0))
        (with-nvn-emit-batch (cb (* 6 (wrap 32 n)))
          (dotimes (i n)
            (let ((idx (wrap 32 (+ first i)))
                  (buffer (nr64 (+ ranges (* 16 i))))
                  (size (nr64 (+ ranges (* 16 i) 8))))
              (declare (type (unsigned-byte 32) idx) (type (unsigned-byte 64) buffer size))
              (put-addr +nvn-sub-3d+ (mxr :3d set-vertex-stream-a-location-a idx) buffer)
              (mx-model-case
               (:ga10f (put-addr +nvn-sub-3d+ (mxr :3d set-vertex-stream-size-a idx) size))
               (t (let ((limit (if (> size 0) (+ buffer size -1) 0)))
                    (declare (type (unsigned-byte 64) limit))
                    (put-addr +nvn-sub-3d+ (mxr :3d set-vertex-stream-limit-a-a idx) limit)))))))))
  nil)

(defun nvn-cmd-bind-transform-feedback-buffer (cb index address size)
  "stream out buffer INDEX (0 to 3): on with a non-zero ADDRESS, its address and its SIZE in bytes"
  (declare (type (unsigned-byte 64) cb address size) (type (signed-byte 32) index))
  (if (or (< index 0) (> index 3))
      (when (nvn-refuse 46)
        (say 0 "nvn: transform feedback buffer " (udec (wrap 32 index)) ", not 0 to 3: not bound"))
      (with-nvn-emit-batch (cb 5)
        (put-inc +nvn-sub-3d+ (mxr :3d set-stream-out-buffer-enable index) 4)
        (put (if (= address 0) 0 1))
        (put (ldb (byte 8 32) address))
        (put (ldb (byte 32 0) address))
        (put (wrap 32 (min size #x7FFFFFFF)))))
  nil)

(defun nvn-cmd-bind-transform-feedback-buffers (cb first n ranges)
  (declare (type (unsigned-byte 64) cb ranges) (type (signed-byte 32) first n))
  (when (and (> n 0) (/= ranges 0))
    (dotimes (i n)
      (nvn-cmd-bind-transform-feedback-buffer cb (+ first i) (nr64 (+ ranges (* 16 i))) (nr64 (+ ranges (* 16 i) 8)))))
  nil)

;;; ---- the hooks ------------------------------------------------------------------------------------------------

(defhook nvn-command-buffer-bind-texture "nvnCommandBufferBindTexture"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (slot :i32) (h :u64)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnshaderstage nvn-int nvn-nvntexturehandle) :weak t
  (nvn-cmd-bind-handle cb stage +bank2-tex+ slot h))
(defhook nvn-command-buffer-bind-textures "nvnCommandBufferBindTextures"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (first :i32) (n :i32) (hs :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnshaderstage nvn-int nvn-int nvn-const-nvntexturehandle*) :weak t
  (nvn-cmd-bind-handles cb stage +bank2-tex+ first n hs 0))
(defhook nvn-command-buffer-bind-textures-deferred "nvnCommandBufferBindTexturesDeferred"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (first :i32) (n :i32) (hs :addr))
  (nvn-cmd-bind-handles cb stage +bank2-tex+ first n hs 1))
(defhook nvn-command-buffer-bind-separate-texture "nvnCommandBufferBindSeparateTexture"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (slot :i32) (h :u64)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnshaderstage nvn-int nvn-nvnseparatetexturehandle) :weak t
  (nvn-cmd-bind-handle cb stage +bank2-septex+ slot h))
(defhook nvn-command-buffer-bind-separate-textures "nvnCommandBufferBindSeparateTextures"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (first :i32) (n :i32) (hs :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnshaderstage nvn-int nvn-int nvn-const-nvnseparatetexturehandle*) :weak t
  (nvn-cmd-bind-handles cb stage +bank2-septex+ first n hs 0))
(defhook nvn-command-buffer-bind-separate-textures-deferred "nvnCommandBufferBindSeparateTexturesDeferred"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (first :i32) (n :i32) (hs :addr))
  (nvn-cmd-bind-handles cb stage +bank2-septex+ first n hs 1))
(defhook nvn-command-buffer-bind-separate-sampler "nvnCommandBufferBindSeparateSampler"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (slot :i32) (h :u64)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnshaderstage nvn-int nvn-nvnseparatesamplerhandle) :weak t
  (nvn-cmd-bind-handle cb stage +bank2-samp+ slot h))
(defhook nvn-command-buffer-bind-separate-samplers "nvnCommandBufferBindSeparateSamplers"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (first :i32) (n :i32) (hs :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnshaderstage nvn-int nvn-int nvn-const-nvnseparatesamplerhandle*) :weak t
  (nvn-cmd-bind-handles cb stage +bank2-samp+ first n hs 0))
(defhook nvn-command-buffer-bind-separate-samplers-deferred "nvnCommandBufferBindSeparateSamplersDeferred"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (first :i32) (n :i32) (hs :addr))
  (nvn-cmd-bind-handles cb stage +bank2-samp+ first n hs 1))
(defhook nvn-command-buffer-bind-image "nvnCommandBufferBindImage"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (slot :i32) (h :u64)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnshaderstage nvn-int nvn-nvnimagehandle) :weak t
  (nvn-cmd-bind-handle cb stage +bank2-img+ slot h))
(defhook nvn-command-buffer-bind-images "nvnCommandBufferBindImages"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (first :i32) (n :i32) (hs :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnshaderstage nvn-int nvn-int nvn-const-nvnimagehandle*) :weak t
  (nvn-cmd-bind-handles cb stage +bank2-img+ first n hs 0))
(defhook nvn-command-buffer-bind-images-deferred "nvnCommandBufferBindImagesDeferred"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (first :i32) (n :i32) (hs :addr))
  (nvn-cmd-bind-handles cb stage +bank2-img+ first n hs 1))
(defhook nvn-command-buffer-bind-storage-buffer "nvnCommandBufferBindStorageBuffer"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (index :i32) (addr :u64) (sz :usize)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnshaderstage nvn-int nvn-nvnbufferaddress nvn-size_t) :weak t
  (nvn-cmd-bind-storage-buffer cb stage index addr sz))
(defhook nvn-command-buffer-bind-storage-buffers "nvnCommandBufferBindStorageBuffers"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (first :i32) (n :i32) (ranges :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnshaderstage nvn-int nvn-int nvn-const-nvnbufferrange*) :weak t
  (nvn-cmd-bind-storage-buffers cb stage first n ranges 0))
(defhook nvn-command-buffer-bind-storage-buffers-deferred "nvnCommandBufferBindStorageBuffersDeferred"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (first :i32) (n :i32) (ranges :addr))
  (nvn-cmd-bind-storage-buffers cb stage first n ranges 1))
(defhook nvn-command-buffer-bind-uniform-buffers "nvnCommandBufferBindUniformBuffers"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (first :i32) (n :i32) (ranges :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-nvnshaderstage nvn-int nvn-int nvn-const-nvnbufferrange*) :weak t
  (nvn-cmd-bind-uniform-buffers cb stage first n ranges 0))
(defhook nvn-command-buffer-bind-uniform-buffers-deferred "nvnCommandBufferBindUniformBuffersDeferred"
  :family command-buffer :ret :void :args ((cb :addr) (stage :i32) (first :i32) (n :i32) (ranges :addr))
  (nvn-cmd-bind-uniform-buffers cb stage first n ranges 1))
(defhook nvn-command-buffer-bind-vertex-buffers "nvnCommandBufferBindVertexBuffers"
  :family command-buffer :ret :void :args ((cb :addr) (first :i32) (n :i32) (ranges :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-int nvn-int nvn-const-nvnbufferrange*) :weak t
  (nvn-cmd-bind-vertex-buffers cb first n ranges))
(defhook nvn-command-buffer-bind-transform-feedback-buffer "nvnCommandBufferBindTransformFeedbackBuffer"
  :family command-buffer :ret :void :args ((cb :addr) (index :i32) (addr :u64) (sz :usize)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-int nvn-nvnbufferaddress nvn-size_t)
  (nvn-cmd-bind-transform-feedback-buffer cb index addr sz))
(defhook nvn-command-buffer-bind-transform-feedback-buffers "nvnCommandBufferBindTransformFeedbackBuffers"
  :family command-buffer :ret :void :args ((cb :addr) (first :i32) (n :i32) (ranges :addr)) :nvn-ret nvn-void :nvn-args (nvn-nvncommandbuffer* nvn-int nvn-int nvn-const-nvnbufferrange*)
  (nvn-cmd-bind-transform-feedback-buffers cb first n ranges))
