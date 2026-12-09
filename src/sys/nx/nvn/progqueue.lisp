;;;; progqueue.lisp - NVNprogramBuilder, the rest of NVNprogram, and the rest of NVNqueueBuilder and NVNqueue.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/gpu/nvn/nvn_object.c and nvn_queue.c ([SCARLETNX]).
;;;;
;;;; The program builder is the Ounce's (API 231): the shader data that
;;;; nvnProgramInitializeFromBuilder gives to SetShaders, and fields that
;;;; are kept for their getters. There is no ray tracing and no subroutine
;;;; linkage here yet: their calls give what ScarletNX gives, and the ones
;;;; that a game sizes memory with say once that the answer is made up.
;;;; The queue builder's size getters say whether the game set the size,
;;;; as the driver answers. nvnQueueAcquireTexture is left with the window
;;;; calls, whose state it reads.

(in-package :sys.nx.nvn)

;; NVNprogramBuilder (fits 0x64)
(defconstant +pgb-device+ 0)
(defconstant +pgb-sample-shading+ 8)
(defconstant +pgb-shader-count+ 12)
(defconstant +pgb-shaders+ 16)
(defconstant +pgb-rt-modules+ 24)
(defconstant +pgb-rt-module-ptr+ 32)
(defconstant +pgb-max-callable+ 40)
(defconstant +pgb-max-trace+ 44)
(defconstant +pgb-rt-flags+ 48)
(defconstant +pgb-bytes+ 56)

(defun nvn-program-initialize-from-builder (p b)
  "the program of the builder's shader data (NVNshaderData entries), with the builder's sample shading -> 1, or 0
   when SetShaders refuses a stage"
  (declare (type (unsigned-byte 64) p b))
  (nvn-program-initialize p (nr64 (+ b +pgb-device+)))
  (nw16 (+ p +prg-sample-shading+) (logand (nr32 (+ b +pgb-sample-shading+)) #xFFFF))
  (nvn-program-set-shaders-at p (nr32 (+ b +pgb-shader-count+)) (nr64 (+ b +pgb-shaders+)) 16))

(defun nvn-qb-size (b bit at out)
  "whether the game set the size (BIT of the builder's set mask), and at OUT the size it set, 0 when none"
  (declare (type (unsigned-byte 64) b out) (type (unsigned-byte 32) bit at))
  (let ((set (/= (logand (nr8 (+ b +qb-set+)) bit) 0)))
    (nw32 out (if set (nr32 (+ b at)) 0))
    (if set 1 0)))

;;; ---- the hooks ---------------------------------------------------------------------------------------------

(defhook nvn-program-builder-set-defaults (b)
  (nvn-zero b +pgb-bytes+) (nw32 (+ b +pgb-max-callable+) 2) (nw32 (+ b +pgb-max-trace+) 2) 0)
(defhook nvn-program-builder-set-device (b d) (nw64 (+ b +pgb-device+) d) 0)
(defhook nvn-program-builder-get-device (b) (nr64 (+ b +pgb-device+)))
(defhook nvn-program-builder-set-sample-shading (b mode) (nw32 (+ b +pgb-sample-shading+) (wrap 32 mode)) 0)
(defhook nvn-program-builder-get-sample-shading (b) (nr32 (+ b +pgb-sample-shading+)))
(defhook nvn-program-builder-set-shaders (b n sd)
  (nw32 (+ b +pgb-shader-count+) (wrap 32 n)) (nw64 (+ b +pgb-shaders+) sd) 0)
(defhook nvn-program-builder-get-shaders (b) (nr64 (+ b +pgb-shaders+)))
(defhook nvn-program-builder-get-shader-count (b) (nr32 (+ b +pgb-shader-count+)))
;; the debug data hashes are for NVIDIA's tools: the release driver keeps none
(defhook nvn-program-builder-set-debug-data-hashes (b n hashes) 0)
(defhook nvn-program-builder-get-debug-data-hashes (b) 0)
(defhook nvn-program-builder-set-ray-tracing-modules (b n modules)
  (nw32 (+ b +pgb-rt-modules+) (wrap 32 n)) (nw64 (+ b +pgb-rt-module-ptr+) modules) 0)
(defhook nvn-program-builder-set-max-callable-recursion-depth (b depth)
  (nw32 (+ b +pgb-max-callable+) (wrap 32 depth)) 0)
(defhook nvn-program-builder-get-max-callable-recursion-depth (b) (nr32 (+ b +pgb-max-callable+)))
(defhook nvn-program-builder-set-max-trace-recursion-depth (b depth) (nw32 (+ b +pgb-max-trace+) (wrap 32 depth)) 0)
(defhook nvn-program-builder-get-max-trace-recursion-depth (b) (nr32 (+ b +pgb-max-trace+)))
(defhook nvn-program-builder-set-program-ray-tracing-flags (b flags) (nw32 (+ b +pgb-rt-flags+) (wrap 32 flags)) 0)
(defhook nvn-program-builder-get-program-ray-tracing-flags (b) (nr32 (+ b +pgb-rt-flags+)))
;; the builder's subroutine linkage: ScarletNX's builder keeps none either
(defhook nvn-program-builder-set-subroutine-linkage (b n maps) 0)
(defhook nvn-program-builder-get-subroutine-linkage (b) 0)
(defhook nvn-program-builder-get-subroutine-linkage-count (b) 0)

(defhook nvn-program-initialize-from-builder (p b) (nvn-program-initialize-from-builder p b))
(defhook nvn-program-set-shaders-ext (p n sd) (nvn-program-set-shaders-at p (wrap 32 n) sd #x18))
;; the mode of the program's draws (0 as the program says, 1 each sample, 2 not each sample), kept until the draws
;; take it
(defhook nvn-program-set-sample-shading (p mode)
  (nw16 (+ p +prg-sample-shading+) (logior (logand (nr16 (+ p +prg-sample-shading+)) #xFF00) (logand mode #x3F))) 0)
;; the linkage maps of the program's subroutines: refused (0) when no stage declares subroutines
(defhook nvn-program-set-subroutine-linkage (p n maps)
  (let ((sub-mask (if (and (/= p 0) (= (nr32 (+ p +prg-magic+)) +nvn-magic-prg+))
                      (nr8 (+ p +prg-sub-mask+))
                      0)))
    (declare (type (unsigned-byte 8) sub-mask))
    (if (or (= p 0) (= maps 0) (<= n 0) (> n 6) (= sub-mask 0))
        0
        (let ((seen 0)
              (ok t))
          (declare (type (unsigned-byte 8) seen))
          (dotimes (i n)
            (let* ((addr (nr64 (+ maps (* 8 i))))
                   (magic (if (= addr 0) 0 (nr32 addr)))
                   (stage (if (= addr 0) 6 (nr32 (+ addr 4)))))
              (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 32) magic stage))
              (if (or (= addr 0) (/= magic #xFABFFABC) (> stage 5)
                      (logbitp stage seen) (not (logbitp stage sub-mask)))
                  (setq ok nil)
                  (setq seen (logior seen (ash 1 stage))))))
          (if (and ok (= seen sub-mask))
              (progn
                (when (nvn-say-once 29)
                  (say 0 "nvn: a program's subroutine linkage, which xspe keeps no record of yet (the first; the others are"
                       " not said)"))
                1)
              0)))))
;; no ray tracing yet: a game sizes memory by the largest of these, and a size of 0 stops it; this one is made up
(defhook nvn-program-get-scratch-bytes-per-warp (p)
  (when (nvn-say-once 30) (say 0 "nvn: a program's scratch bytes asked for, and made up: no ray tracing yet"))
  #x1000)
(defhook nvn-program-get-shader-group-handle (p)
  (when (nvn-say-once 31) (say 0 "nvn: a program's shader group handles asked for: no ray tracing yet"))
  0)
;; the driver's SetShaders sets the subtile size to 0, and nothing in the API sets it otherwise
(defhook nvn-program-get-subtile-size (p) 0)

(defhook nvn-queue-builder-get-device (b) (nr64 (+ b +qb-device+)))
(defhook nvn-queue-builder-get-flags (b) (nr32 (+ b +qb-flags+)))
(defhook nvn-queue-builder-get-memory (b) (nr64 (+ b +qb-memory+)))
(defhook nvn-queue-builder-get-memory-size (b) (nr32 (+ b +qb-memory-size+)))
;; the priority, kept for its getter: the queues' submissions run in order, as they come
(defhook nvn-queue-builder-set-queue-priority (b priority) (nw16 (+ b +qb-priority+) (wrap 16 priority)) 0)
(defhook nvn-queue-builder-get-queue-priority (b) (nr16 (+ b +qb-priority+)))
(defhook nvn-queue-builder-get-command-memory-size (b size) (nvn-qb-size b 1 +qb-cmd-size+ size))
(defhook nvn-queue-builder-get-compute-memory-size (b size) (nvn-qb-size b 2 +qb-compute-size+ size))
(defhook nvn-queue-builder-get-control-memory-size (b size) (nvn-qb-size b 4 +qb-ctl-size+ size))
(defhook nvn-queue-builder-get-command-flush-threshold (b size) (nvn-qb-size b 8 +qb-flush-thresh+ size))
;; the Ounce's primary queue of a secondary queue (API 231), kept as ScarletNX keeps it
(defhook nvn-queue-builder-set-primary-queue (b primary) (nw64 (+ b +qb-primary+) primary) 0)
;; no ray tracing yet: no ray tracing memory
(defhook nvn-queue-builder-set-ray-tracing-memory-size (b size) 0)
(defhook nvn-queue-builder-get-ray-tracing-memory-size (b) 0)
(defhook nvn-queue-get-total-ray-tracing-memory-used (q) 0)
;; the release driver's counts of memory used, which only its debug layer keeps
(defhook nvn-queue-get-total-command-memory-used (q) 0)
(defhook nvn-queue-get-total-control-memory-used (q) 0)
(defhook nvn-queue-get-total-compute-memory-used (q) 0)
(defhook nvn-queue-reset-memory-usage-counts (q) 0)
;; GPU_NO_ERROR (0): nothing here can fault a channel of the GPU, and the error info is only for errors
(defhook nvn-queue-get-error (q info) 0)
