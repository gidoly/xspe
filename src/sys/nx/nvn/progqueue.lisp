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
(defconstant +pgb-sub-count+ 56)
(defconstant +pgb-sub-maps+ 64)
(defconstant +pgb-bytes+ 72)

(defun nvn-program-set-subroutine-linkage-maps (p n maps)
  "validate and bind N subroutine linkage maps from guest array MAPS onto NVNprogram P -> 1 or 0"
  (declare (type (unsigned-byte 64) p maps) (type (signed-byte 32) n))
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
                   (stage (if (= addr 0) 6 (nr32 (+ addr 4)))))
              (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 32) stage))
              (if (or (= addr 0) (> stage 5)
                      (logbitp stage seen) (not (logbitp stage sub-mask))
                      (not (nvn-sub-map-valid addr stage)))
                  (setq ok nil)
                  (setq seen (logior seen (ash 1 stage))))))
          (if (and ok (= seen sub-mask))
              (progn
                (nvn-sub-clear p)
                (dotimes (i n)
                  (let* ((addr (nr64 (+ maps (* 8 i))))
                         (stage (nr32 (+ addr 4))))
                    (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 32) stage))
                    (nvn-sub-set p stage addr)))
                1)
              0)))))

(defun nvn-program-initialize-from-builder (p b)
  "the program of the builder's shader data (NVNshaderData entries), with the builder's sample shading and
   optional subroutine linkage -> 1, or 0 when SetShaders or SetSubroutineLinkage refuses"
  (declare (type (unsigned-byte 64) p b))
  (nvn-program-initialize p (nr64 (+ b +pgb-device+)))
  (nw16 (+ p +prg-sample-shading+) (logand (nr32 (+ b +pgb-sample-shading+)) #xFFFF))
  (let ((ok (nvn-program-set-shaders-at p (nr32 (+ b +pgb-shader-count+)) (nr64 (+ b +pgb-shaders+)) 16)))
    (declare (type (unsigned-byte 32) ok))
    (if (and (= ok 1) (/= (nr8 (+ p +prg-sub-mask+)) 0)
             (> (nr32 (+ b +pgb-sub-count+)) 0) (/= (nr64 (+ b +pgb-sub-maps+)) 0))
        (nvn-program-set-subroutine-linkage-maps p (sext 32 (nr32 (+ b +pgb-sub-count+)))
                                                 (nr64 (+ b +pgb-sub-maps+)))
        ok)))

(defun nvn-qb-size (b bit at out)
  "whether the game set the size (BIT of the builder's set mask), and at OUT the size it set, 0 when none"
  (declare (type (unsigned-byte 64) b out) (type (unsigned-byte 32) bit at))
  (let ((set (/= (logand (nr8 (+ b +qb-set+)) bit) 0)))
    (nw32 out (if set (nr32 (+ b at)) 0))
    (if set 1 0)))

;;; ---- the hooks ---------------------------------------------------------------------------------------------

(defhook nvn-program-builder-set-defaults "nvnProgramBuilderSetDefaults"
  :family program :ret :void :args ((b :addr))
  (nvn-zero b +pgb-bytes+) (nw32 (+ b +pgb-max-callable+) 2) (nw32 (+ b +pgb-max-trace+) 2) 0)
(defhook nvn-program-builder-set-device "nvnProgramBuilderSetDevice"
  :family program :ret :void :args ((b :addr) (d :addr))
  (nw64 (+ b +pgb-device+) d) 0)
(defhook nvn-program-builder-get-device "nvnProgramBuilderGetDevice"
  :family program :ret :addr :args ((b :addr))
  (nr64 (+ b +pgb-device+)))
(defhook nvn-program-builder-set-sample-shading "nvnProgramBuilderSetSampleShading"
  :family program :ret :void :args ((b :addr) (mode :i32))
  (nw32 (+ b +pgb-sample-shading+) (wrap 32 mode)) 0)
(defhook nvn-program-builder-get-sample-shading "nvnProgramBuilderGetSampleShading"
  :family program :ret :i32 :args ((b :addr))
  (nr32 (+ b +pgb-sample-shading+)))
(defhook nvn-program-builder-set-shaders "nvnProgramBuilderSetShaders"
  :family program :ret :void :args ((b :addr) (n :i32) (sd :addr))
  (nw32 (+ b +pgb-shader-count+) (wrap 32 n)) (nw64 (+ b +pgb-shaders+) sd) 0)
(defhook nvn-program-builder-get-shaders "nvnProgramBuilderGetShaders"
  :family program :ret :addr :args ((b :addr))
  (nr64 (+ b +pgb-shaders+)))
(defhook nvn-program-builder-get-shader-count "nvnProgramBuilderGetShaderCount"
  :family program :ret :i32 :args ((b :addr))
  (nr32 (+ b +pgb-shader-count+)))
;; the debug data hashes are for NVIDIA's tools: the release driver keeps none
(defhook nvn-program-builder-set-debug-data-hashes "nvnProgramBuilderSetDebugDataHashes"
  :family program :ret :void :args ((b :addr) (n :i32) (hashes :addr))
  0)
(defhook nvn-program-builder-get-debug-data-hashes "nvnProgramBuilderGetDebugDataHashes"
  :family program :ret :addr :args ((b :addr))
  0)
(defhook nvn-program-builder-set-ray-tracing-modules "nvnProgramBuilderSetRayTracingModules"
  :family program :ret :void :args ((b :addr) (n :i32) (modules :addr))
  (nw32 (+ b +pgb-rt-modules+) (wrap 32 n)) (nw64 (+ b +pgb-rt-module-ptr+) modules) 0)
(defhook nvn-program-builder-set-max-callable-recursion-depth "nvnProgramBuilderSetMaxCallableRecursionDepth"
  :family program :ret :void :args ((b :addr) (depth :i32))
  (nw32 (+ b +pgb-max-callable+) (wrap 32 depth)) 0)
(defhook nvn-program-builder-get-max-callable-recursion-depth "nvnProgramBuilderGetMaxCallableRecursionDepth"
  :family program :ret :i32 :args ((b :addr))
  (nr32 (+ b +pgb-max-callable+)))
(defhook nvn-program-builder-set-max-trace-recursion-depth "nvnProgramBuilderSetMaxTraceRecursionDepth"
  :family program :ret :void :args ((b :addr) (depth :i32))
  (nw32 (+ b +pgb-max-trace+) (wrap 32 depth)) 0)
(defhook nvn-program-builder-get-max-trace-recursion-depth "nvnProgramBuilderGetMaxTraceRecursionDepth"
  :family program :ret :i32 :args ((b :addr))
  (nr32 (+ b +pgb-max-trace+)))
(defhook nvn-program-builder-set-program-ray-tracing-flags "nvnProgramBuilderSetProgramRayTracingFlags"
  :family program :ret :void :args ((b :addr) (flags :i32))
  (nw32 (+ b +pgb-rt-flags+) (wrap 32 flags)) 0)
(defhook nvn-program-builder-get-program-ray-tracing-flags "nvnProgramBuilderGetProgramRayTracingFlags"
  :family program :ret :i32 :args ((b :addr))
  (nr32 (+ b +pgb-rt-flags+)))
;; the builder's subroutine linkage: stored for getters and applied in InitializeFromBuilder
(defhook nvn-program-builder-set-subroutine-linkage "nvnProgramBuilderSetSubroutineLinkage"
  :family program :ret :void :args ((b :addr) (n :i32) (maps :addr))
  (when (/= b 0)
    (nw32 (+ b +pgb-sub-count+) (wrap 32 n))
    (nw64 (+ b +pgb-sub-maps+) maps))
  0)
(defhook nvn-program-builder-get-subroutine-linkage "nvnProgramBuilderGetSubroutineLinkage"
  :family program :ret :addr :args ((b :addr))
  (if (= b 0) 0 (nr64 (+ b +pgb-sub-maps+))))
(defhook nvn-program-builder-get-subroutine-linkage-count "nvnProgramBuilderGetSubroutineLinkageCount"
  :family program :ret :i32 :args ((b :addr))
  (if (= b 0) 0 (nr32 (+ b +pgb-sub-count+))))

(defhook nvn-program-initialize-from-builder "nvnProgramInitializeFromBuilder"
  :family program :ret :bool :args ((p :addr) (b :addr))
  (nvn-program-initialize-from-builder p b))
(defhook nvn-program-set-shaders-ext "nvnProgramSetShadersExt"
  :family program :ret :bool :args ((p :addr) (n :i32) (sd :addr))
  (nvn-program-set-shaders-at p (wrap 32 n) sd #x18))
;; the mode of the program's draws (0 as the program says, 1 each sample, 2 not each sample), kept until the draws
;; take it
(defhook nvn-program-set-sample-shading "nvnProgramSetSampleShading"
  :family program :ret :void :args ((p :addr) (mode :i32))
  (nw16 (+ p +prg-sample-shading+) (logior (logand (nr16 (+ p +prg-sample-shading+)) #xFF00) (logand mode #x3F))) 0)
;; validate an 80-byte 0xFABFFABC NVN subroutine linkage map (ScarletNX nvn_object.c sub_linkage_fields)
(defun nvn-sub-map-valid (addr stage)
  (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 32) stage))
  (when (or (= addr 0) (/= (nr32 addr) #xFABFFABC) (/= (nr32 (+ addr 4)) stage) (> stage 5))
    (return-from nvn-sub-map-valid nil))
  (let* ((bytes (nr32 (+ addr 20)))
         (absolute (nr32 (+ addr 28)))
         (table (nr32 (+ addr 36)))
         (labels (nr32 (+ addr 40)))
         (code (nr32 (+ addr 48)))
         (calls (nr32 (+ addr 56)))
         (call-off (nr32 (+ addr 60)))
         (funcs (nr32 (+ addr 64)))
         (targs (nr32 (+ addr 68)))
         (entries (nr32 (+ addr 76))))
    (declare (type (unsigned-byte 32) bytes absolute table labels code calls call-off funcs targs entries))
    (when (or (< bytes 80) (> bytes #x1000000) (> absolute 1)
              (> (+ (the (unsigned-byte 64) table) entries) 16384)
              (and (> labels 0)
                   (or (< code 80) (/= (logand code 3) 0)
                       (> (+ (the (unsigned-byte 64) code) (* 4 (the (unsigned-byte 64) labels))) bytes)))
              (and (> calls 0)
                   (or (< call-off 80) (/= (logand call-off 3) 0)
                       (> (+ (the (unsigned-byte 64) call-off) (* 16 (the (unsigned-byte 64) calls))) bytes))))
      (return-from nvn-sub-map-valid nil))
    (let ((total 0))
      (declare (type (unsigned-byte 64) total))
      (dotimes (i calls)
        (let* ((rec (+ addr call-off (* 16 i)))
               (n (nr32 rec))
               (arr (nr32 (+ rec 4)))
               (start (nr32 (+ rec 8)))
               (end (+ (the (unsigned-byte 64) start) n)))
          (declare (type (unsigned-byte 64) rec end) (type (unsigned-byte 32) n arr start))
          (setq total (+ total arr))
          (when (> n 0)
            (when (or (< funcs 80) (/= (logand funcs 3) 0)
                      (< targs 80) (/= (logand targs 3) 0)
                      (> (+ (the (unsigned-byte 64) funcs) (* 4 end)) bytes)
                      (> (+ (the (unsigned-byte 64) targs) (* 4 end)) bytes))
              (return-from nvn-sub-map-valid nil))
            (dotimes (k n)
              (let ((lbl (nr32 (+ addr targs (* 4 (+ start k))))))
                (declare (type (unsigned-byte 32) lbl))
                (when (>= lbl labels)
                  (return-from nvn-sub-map-valid nil)))))))
      (= total entries))))

;; the linkage maps of the program's subroutines: validated and stored per stage; refused (0) when no stage declares them
(defhook nvn-program-set-subroutine-linkage "nvnProgramSetSubroutineLinkage"
  :family program :ret :bool :args ((p :addr) (n :i32) (maps :addr))
  (nvn-program-set-subroutine-linkage-maps p n maps))
;; no ray tracing yet: a game sizes memory by the largest of these, and a size of 0 stops it; this one is made up
(defhook nvn-program-get-scratch-bytes-per-warp "nvnProgramGetScratchBytesPerWarp"
  :family program :ret :u64 :args ((p :addr))
  (when (nvn-say-once 30) (say 0 "nvn: a program's scratch bytes asked for, and made up: no ray tracing yet"))
  #x1000)
(defhook nvn-program-get-shader-group-handle "nvnProgramGetShaderGroupHandle"
  :family program :ret :void :args ((p :addr))
  (when (nvn-say-once 31) (say 0 "nvn: a program's shader group handles asked for: no ray tracing yet"))
  0)
;; the driver's SetShaders sets the subtile size to 0, and nothing in the API sets it otherwise
(defhook nvn-program-get-subtile-size "nvnProgramGetSubtileSize"
  :family program :ret :i32 :args ((p :addr))
  0)

(defhook nvn-queue-builder-get-device "nvnQueueBuilderGetDevice"
  :family queue :ret :addr :args ((b :addr))
  (nr64 (+ b +qb-device+)))
(defhook nvn-queue-builder-get-flags "nvnQueueBuilderGetFlags"
  :family queue :ret :i32 :args ((b :addr))
  (nr32 (+ b +qb-flags+)))
(defhook nvn-queue-builder-get-memory "nvnQueueBuilderGetMemory"
  :family queue :ret :addr :args ((b :addr))
  (nr64 (+ b +qb-memory+)))
(defhook nvn-queue-builder-get-memory-size "nvnQueueBuilderGetMemorySize"
  :family queue :ret :usize :args ((b :addr))
  (nr32 (+ b +qb-memory-size+)))
;; the priority, kept for its getter: the queues' submissions run in order, as they come
(defhook nvn-queue-builder-set-queue-priority "nvnQueueBuilderSetQueuePriority"
  :family queue :ret :void :args ((b :addr) (priority :i32))
  (nw16 (+ b +qb-priority+) (wrap 16 priority)) 0)
(defhook nvn-queue-builder-get-queue-priority "nvnQueueBuilderGetQueuePriority"
  :family queue :ret :i32 :args ((b :addr))
  (nr16 (+ b +qb-priority+)))
(defhook nvn-queue-builder-get-command-memory-size "nvnQueueBuilderGetCommandMemorySize"
  :family queue :ret :bool :args ((b :addr) (size :addr))
  (nvn-qb-size b 1 +qb-cmd-size+ size))
(defhook nvn-queue-builder-get-compute-memory-size "nvnQueueBuilderGetComputeMemorySize"
  :family queue :ret :bool :args ((b :addr) (size :addr))
  (nvn-qb-size b 2 +qb-compute-size+ size))
(defhook nvn-queue-builder-get-control-memory-size "nvnQueueBuilderGetControlMemorySize"
  :family queue :ret :bool :args ((b :addr) (size :addr))
  (nvn-qb-size b 4 +qb-ctl-size+ size))
(defhook nvn-queue-builder-get-command-flush-threshold "nvnQueueBuilderGetCommandFlushThreshold"
  :family queue :ret :bool :args ((b :addr) (size :addr))
  (nvn-qb-size b 8 +qb-flush-thresh+ size))
;; the Ounce's primary queue of a secondary queue (API 231), kept as ScarletNX keeps it
(defhook nvn-queue-builder-set-primary-queue "nvnQueueBuilderSetPrimaryQueue"
  :family queue :ret :void :args ((b :addr) (primary :addr))
  (nw64 (+ b +qb-primary+) primary) 0)
;; no ray tracing yet: no ray tracing memory
(defhook nvn-queue-builder-set-ray-tracing-memory-size "nvnQueueBuilderSetRayTracingMemorySize"
  :family queue :ret :void :args ((b :addr) (size :u64))
  0)
(defhook nvn-queue-builder-get-ray-tracing-memory-size "nvnQueueBuilderGetRayTracingMemorySize"
  :family queue :ret :u64 :args ((b :addr))
  0)
(defhook nvn-queue-get-total-ray-tracing-memory-used "nvnQueueGetTotalRayTracingMemoryUsed"
  :family queue :ret :u64 :args ((q :addr))
  0)
;; per-queue submitted memory usage counts (command, control, compute)
(defhook nvn-queue-get-total-command-memory-used "nvnQueueGetTotalCommandMemoryUsed"
  :family queue :ret :usize :args ((q :addr))
  (nvn-q-stat-get q 0))
(defhook nvn-queue-get-total-control-memory-used "nvnQueueGetTotalControlMemoryUsed"
  :family queue :ret :usize :args ((q :addr))
  (nvn-q-stat-get q 1))
(defhook nvn-queue-get-total-compute-memory-used "nvnQueueGetTotalComputeMemoryUsed"
  :family queue :ret :usize :args ((q :addr))
  (nvn-q-stat-get q 2))
(defhook nvn-queue-reset-memory-usage-counts "nvnQueueResetMemoryUsageCounts"
  :family queue :ret :void :args ((q :addr))
  (nvn-q-stat-reset q) 0)
;; GPU_NO_ERROR (0): nothing here can fault a channel of the GPU, and the error info is only for errors
(defhook nvn-queue-get-error "nvnQueueGetError"
  :family queue :ret :i32 :args ((q :addr) (info :addr))
  0)
