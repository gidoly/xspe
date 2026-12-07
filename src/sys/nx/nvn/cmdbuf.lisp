;;;; cmdbuf.lisp - NVNcommandBuffer lifecycle, memory management, barriers and descriptor pool binds.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/gpu/nvn/nvn_cmd.c ([SCARLETNX]).

(in-package :sys.nx.nvn)

(defun nvn-cmd-initialize (cb dev)
  (declare (type (unsigned-byte 64) cb dev))
  (nvn-zero cb #x70)
  (nw32 (+ cb +cb-magic+) +nvn-magic-cmd+)
  (nw64 (+ cb +cb-device+) dev)
  1)

(defun nvn-cmd-finalize (cb)
  (declare (type (unsigned-byte 64) cb))
  (nw32 (+ cb +cb-magic+) 0)
  (nw32 (+ cb +cb-recording+) 0)
  nil)

(defun nvn-cmd-add-command-memory (cb pool offset size)
  "attach command memory [pool.gpu + offset, +size) to CB; flushes open segment if recording"
  (declare (type (unsigned-byte 64) cb pool offset size))
  (when (= (nr32 (+ cb +cb-recording+)) 1)
    (nvn-ctl-flush-seg cb))
  (let ((gva (+ (nr64 (+ pool +mp-gpu+)) offset)))
    (declare (type (unsigned-byte 64) gva))
    (nw64 (+ cb +cb-cmd-gpu-base+) gva)
    (nw64 (+ cb +cb-cmd-gpu-cur+) gva)
    (nw64 (+ cb +cb-cmd-gpu-end+) (+ gva size))
    (nw64 (+ cb +cb-seg-gpu+) gva)
    (nw32 (+ cb +cb-seg-words+) 0))
  nil)

(defun nvn-cmd-add-control-memory (cb memory size)
  "attach control memory [memory, +size) to CB"
  (declare (type (unsigned-byte 64) cb memory size))
  (nw64 (+ cb +cb-ctl-base+) memory)
  (nw64 (+ cb +cb-ctl-cur+) memory)
  (nw64 (+ cb +cb-ctl-end+) (+ memory size))
  nil)

(defun nvn-cmd-get-command-memory-size (cb)
  (declare (type (unsigned-byte 64) cb))
  (- (nr64 (+ cb +cb-cmd-gpu-end+)) (nr64 (+ cb +cb-cmd-gpu-base+))))

(defun nvn-cmd-get-command-memory-used (cb)
  (declare (type (unsigned-byte 64) cb))
  (- (nr64 (+ cb +cb-cmd-gpu-cur+)) (nr64 (+ cb +cb-cmd-gpu-base+))))

(defun nvn-cmd-get-command-memory-free (cb)
  (declare (type (unsigned-byte 64) cb))
  (- (nr64 (+ cb +cb-cmd-gpu-end+)) (nr64 (+ cb +cb-cmd-gpu-cur+))))

(defun nvn-cmd-get-control-memory-size (cb)
  (declare (type (unsigned-byte 64) cb))
  (- (nr64 (+ cb +cb-ctl-end+)) (nr64 (+ cb +cb-ctl-base+))))

(defun nvn-cmd-get-control-memory-used (cb)
  (declare (type (unsigned-byte 64) cb))
  (- (nr64 (+ cb +cb-ctl-cur+)) (nr64 (+ cb +cb-ctl-base+))))

(defun nvn-cmd-get-control-memory-free (cb)
  (declare (type (unsigned-byte 64) cb))
  (- (nr64 (+ cb +cb-ctl-end+)) (nr64 (+ cb +cb-ctl-cur+))))

(defun nvn-cmd-begin-recording (cb)
  (declare (type (unsigned-byte 64) cb))
  (nw32 (+ cb +cb-recording+) 1)
  (nw64 (+ cb +cb-seg-gpu+) (nr64 (+ cb +cb-cmd-gpu-cur+)))
  (nw32 (+ cb +cb-seg-words+) 0)
  (nw64 (+ cb +cb-ctl-begin+) (nr64 (+ cb +cb-ctl-cur+)))
  nil)

(defun nvn-cmd-end-recording (cb)
  "end recording on CB, flush final segment and terminator -> NVNcommandHandle (control stream address)"
  (declare (type (unsigned-byte 64) cb))
  (nvn-ctl-flush-seg cb)
  (nvn-ctl-end cb)
  (nw32 (+ cb +cb-recording+) 0)
  (nr64 (+ cb +cb-ctl-begin+)))

(defun nvn-cmd-call-commands (cb num-commands handles)
  "record CALL entries for NUM-COMMANDS handles from guest array HANDLES"
  (declare (type (unsigned-byte 64) cb handles) (type (unsigned-byte 32) num-commands))
  (nvn-ctl-flush-seg cb)
  (dotimes (i num-commands)
    (let ((h (nr64 (+ handles (* 8 i)))))
      (declare (type (unsigned-byte 64) h))
      (when (/= h 0)
        (nvn-ctl-write cb +nvn-ctl-call+ 0 h))))
  nil)

(defun nvn-cmd-barrier (cb barrier)
  "translate NVNbarrierBits into Maxwell 3D barrier and cache invalidation methods"
  (declare (type (unsigned-byte 64) cb) (type (unsigned-byte 32) barrier))
  (when (/= (logand barrier (logior +nvn-barrier-order-primitives+ +nvn-barrier-order-fragments+
                                    +nvn-barrier-order-indirect+))
            0)
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d wait-for-idle) 0))
  (when (/= (logand barrier +nvn-barrier-order-fragments-tiled+) 0)
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d tiled-cache-barrier) 0))
  (when (/= (logand barrier +nvn-barrier-inv-texture+) 0)
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d invalidate-texture-data-cache-no-wfi) 0))
  (when (/= (logand barrier +nvn-barrier-inv-shader+) 0)
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d invalidate-shader-caches-no-wfi)
                  (mxw :3d invalidate-shader-caches-no-wfi (instruction true))))
  (when (/= (logand barrier +nvn-barrier-inv-tex-desc+) 0)
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d invalidate-texture-header-cache-no-wfi) 0)
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d invalidate-sampler-cache-no-wfi) 0))
  (when (/= (logand barrier +nvn-barrier-inv-zcull+) 0)
    (nvn-emit-imm cb +nvn-sub-3d+ (mxr :3d invalidate-zcull) 0))
  nil)

(defun nvn-cmd-set-texture-pool (cb tp)
  "bind NVNtexturePool TP on both 3D and Compute engines"
  (declare (type (unsigned-byte 64) cb tp))
  (let* ((pool (nr64 (+ tp +dpool-pool+)))
         (gva (+ (nr64 (+ pool +mp-gpu+)) (nr32 (+ tp +dpool-offset+))))
         (cnt (nr32 (+ tp +dpool-count+)))
         (lim (if (> cnt 0) (- cnt 1) 0)))
    (declare (type (unsigned-byte 64) pool gva) (type (unsigned-byte 32) cnt lim))
    (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-tex-header-pool-a) 3)
    (nvn-emit-word cb (ldb (byte 8 32) gva))
    (nvn-emit-word cb (ldb (byte 32 0) gva))
    (nvn-emit-word cb lim)
    (nvn-emit-inc cb +nvn-sub-compute+ (mxr :compute set-tex-header-pool-a) 3)
    (nvn-emit-word cb (ldb (byte 8 32) gva))
    (nvn-emit-word cb (ldb (byte 32 0) gva))
    (nvn-emit-word cb lim))
  nil)

(defun nvn-cmd-set-sampler-pool (cb sp)
  "bind NVNsamplerPool SP on both 3D and Compute engines"
  (declare (type (unsigned-byte 64) cb sp))
  (let* ((pool (nr64 (+ sp +dpool-pool+)))
         (gva (+ (nr64 (+ pool +mp-gpu+)) (nr32 (+ sp +dpool-offset+))))
         (cnt (nr32 (+ sp +dpool-count+)))
         (lim (if (> cnt 0) (- cnt 1) 0)))
    (declare (type (unsigned-byte 64) pool gva) (type (unsigned-byte 32) cnt lim))
    (nvn-emit-inc cb +nvn-sub-3d+ (mxr :3d set-tex-sampler-pool-a) 3)
    (nvn-emit-word cb (ldb (byte 8 32) gva))
    (nvn-emit-word cb (ldb (byte 32 0) gva))
    (nvn-emit-word cb lim)
    (nvn-emit-inc cb +nvn-sub-compute+ (mxr :compute set-tex-sampler-pool-a) 3)
    (nvn-emit-word cb (ldb (byte 8 32) gva))
    (nvn-emit-word cb (ldb (byte 32 0) gva))
    (nvn-emit-word cb lim))
  nil)
