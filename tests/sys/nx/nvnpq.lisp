;; nvnpq.lisp - the program builder, program and queue calls of src/sys/nx/nvn/progqueue.lisp.
;; SPDX-License-Identifier: GPL-3.0-or-later
;; The values to check by hand:
;;  - the program builder's defaults: all 0 but the recursion depths (2 2); each getter gives back its setter's;
;;    the debug hashes and the builder's linkage are none (0);
;;  - InitializeFromBuilder with no shaders: true, the program's magic, the device, the sample shading 1;
;;  - SetShadersExt reads its entries #x18 bytes apart: the bad control header at #x18 refuses it (0), and the
;;    same entries read 16 bytes apart (SetShaders) take the empty entry at 16 (1);
;;  - SetSampleShading keeps the mode in the low byte (2); a subroutine linkage is refused (0) without
;;    subroutines, and accepted (1, said once) when the stage declares them and the map matches; scratch bytes
;;    #x1000 (said once); subtile size 0;
;;  - the queue builder keeps its device over SetDefaults; priority 100, then 7; a size that SetDefaults gave reads
;;    false and 0, a size the game set true and the size; flags, memory and its size; the primary queue;
;;  - the queue's error 0, the memory counts 0; every name of the group resolves but nvnQueueAcquireTexture.
(in-package :sys.nx.nvn)

(host-wmem-reserve 39)

(defconstant +pb+ #x1000010000)     ; a program builder
(defconstant +p+ #x1000011000)      ; a program
(defconstant +sd+ #x1000012000)     ; shader data entries
(defconstant +ctl+ #x1000012800)    ; a bad control section
(defconstant +qb+ #x1000013000)     ; a queue builder
(defconstant +o+ #x1000020000)      ; the outputs
(defconstant +str+ #x1000030000)    ; the names to look up

(defun show (what &rest vs) (format t "~A:~{ ~X~}~%" what vs))
(defun put-name (a text)
  (loop for c across text for k from 0 do (nw8 (+ a k) (char-code c)))
  (nw8 (+ a (length text)) 0)
  a)
(hook-install)
(defun lookup (name) (nvn-device-get-proc-address 0 (put-name +str+ name)))
(defun trap (name &rest args)
  "call the stub that NAME's lookup gave, with ARGS in X0.., from 0x400000 -> X0"
  (let ((cpu (make-a64)) (stub (lookup name)))
    (loop for a in args for i from 0 do (setf (aref (a64-x cpu) i) a))
    (setf (aref (a64-x cpu) 30) #x400000)
    (hook-trap cpu (ldb (byte 16 5) (nr32 stub)))
    (aref (a64-x cpu) 0)))

;;; ---- the program builder ----------------------------------------------------------------------------------

(nvn-zero +pb+ 64)
(nw64 +pb+ #xFFFF)
(trap "nvnProgramBuilderSetDefaults" +pb+)
(show "builder defaults: device, sample shading, count, shaders, callable, trace, flags"
      (trap "nvnProgramBuilderGetDevice" +pb+) (trap "nvnProgramBuilderGetSampleShading" +pb+)
      (trap "nvnProgramBuilderGetShaderCount" +pb+) (trap "nvnProgramBuilderGetShaders" +pb+)
      (trap "nvnProgramBuilderGetMaxCallableRecursionDepth" +pb+) (trap "nvnProgramBuilderGetMaxTraceRecursionDepth" +pb+)
      (trap "nvnProgramBuilderGetProgramRayTracingFlags" +pb+))
(trap "nvnProgramBuilderSetDevice" +pb+ #xD0)
(trap "nvnProgramBuilderSetSampleShading" +pb+ 1)
(trap "nvnProgramBuilderSetShaders" +pb+ 0 +sd+)
(trap "nvnProgramBuilderSetMaxCallableRecursionDepth" +pb+ 5)
(trap "nvnProgramBuilderSetMaxTraceRecursionDepth" +pb+ 6)
(trap "nvnProgramBuilderSetProgramRayTracingFlags" +pb+ 3)
(trap "nvnProgramBuilderSetRayTracingModules" +pb+ 2 #x1234)
(trap "nvnProgramBuilderSetDebugDataHashes" +pb+ 2 #x1234)
(trap "nvnProgramBuilderSetSubroutineLinkage" +pb+ 2 #x1234)
(show "builder set: device, sample shading, count, shaders is +sd+, 5, 6, 3; hashes, linkage, linkage count"
      (trap "nvnProgramBuilderGetDevice" +pb+) (trap "nvnProgramBuilderGetSampleShading" +pb+)
      (trap "nvnProgramBuilderGetShaderCount" +pb+) (if (= (trap "nvnProgramBuilderGetShaders" +pb+) +sd+) 1 0)
      (trap "nvnProgramBuilderGetMaxCallableRecursionDepth" +pb+) (trap "nvnProgramBuilderGetMaxTraceRecursionDepth" +pb+)
      (trap "nvnProgramBuilderGetProgramRayTracingFlags" +pb+) (trap "nvnProgramBuilderGetDebugDataHashes" +pb+)
      (trap "nvnProgramBuilderGetSubroutineLinkage" +pb+) (trap "nvnProgramBuilderGetSubroutineLinkageCount" +pb+))

;;; ---- the program ------------------------------------------------------------------------------------------

(show "InitializeFromBuilder: ok, magic is the program's, device, sample shading"
      (trap "nvnProgramInitializeFromBuilder" +p+ +pb+) (if (= (nr32 (+ +p+ +prg-magic+)) +nvn-magic-prg+) 1 0)
      (nr64 (+ +p+ +prg-device+)) (nr16 (+ +p+ +prg-sample-shading+)))
(nvn-zero +sd+ 64)
(nw32 +ctl+ #xBAD)
(nw64 (+ +sd+ #x18 8) +ctl+)
(show "SetShadersExt over 2 entries (bad control at #x18), SetShaders over the same"
      (trap "nvnProgramSetShadersExt" +p+ 2 +sd+) (trap "nvnProgramSetShaders" +p+ 2 +sd+))
(trap "nvnProgramSetSampleShading" +p+ 2)
(show "sample shading 2" (nr16 (+ +p+ +prg-sample-shading+)))
(show "subroutine linkage without subroutines (1, 0 and 7 maps)" (trap "nvnProgramSetSubroutineLinkage" +p+ 1 +o+)
      (trap "nvnProgramSetSubroutineLinkage" +p+ 0 +o+) (trap "nvnProgramSetSubroutineLinkage" +p+ 7 +o+))
(nvn-zero +ctl+ #x7D0)
(nw32 +ctl+ +nvn-ctrl-magic+)
(nw32 (+ +ctl+ 4) 1)
(nw32 (+ +ctl+ 8) 8)
(nw32 (+ +ctl+ +nvn-ctrl-off+) #x100)
(nw32 (+ +ctl+ +nvn-ctrl-cb+) #x100)
(nw32 (+ +ctl+ +nvn-ctrl-size+) #x200)
(nw32 (+ +ctl+ +nvn-ctrl-stage+) 0)
(nw8 (+ +ctl+ +nvn-ctrl-va-skip+) 1)
(nvn-zero +sd+ 16)
(nw64 +sd+ #x10000000)
(nw64 (+ +sd+ 8) +ctl+)
(trap "nvnProgramSetShaders" +p+ 1 +sd+)
(nvn-zero +o+ #x120)
(nw32 +o+ #xFABFFABC)
(nw32 (+ +o+ 4) 0)
(nw32 (+ +o+ 20) 80)
(nw64 (+ +o+ #x100) +o+)
(let ((ok-sub (trap "nvnProgramSetSubroutineLinkage" +p+ 1 (+ +o+ #x100))))
  (nw32 (+ +o+ 4) 1)
  (let ((bad-stage (trap "nvnProgramSetSubroutineLinkage" +p+ 1 (+ +o+ #x100))))
    (nw32 (+ +o+ 4) 0)
    (nw32 (+ +o+ 20) 40)
    (show "subroutine linkage with stage 0 subroutines (valid, wrong stage, truncated)"
          ok-sub bad-stage (trap "nvnProgramSetSubroutineLinkage" +p+ 1 (+ +o+ #x100)))))
(show "scratch bytes, subtile size" (trap "nvnProgramGetScratchBytesPerWarp" +p+) (trap "nvnProgramGetSubtileSize" +p+))
(trap "nvnProgramGetShaderGroupHandle" +p+)

;;; ---- the queue builder and the queue ----------------------------------------------------------------------

(nvn-zero +qb+ 64)
(nvn-queue-builder-set-device +qb+ #xD0)
(nvn-queue-builder-set-defaults +qb+)
(nw64 +o+ #xAAAAAAAAAAAAAAAA)
(show "queue builder defaults: device, priority, command size set and size, flags"
      (trap "nvnQueueBuilderGetDevice" +qb+) (trap "nvnQueueBuilderGetQueuePriority" +qb+)
      (trap "nvnQueueBuilderGetCommandMemorySize" +qb+ +o+) (nr64 +o+) (trap "nvnQueueBuilderGetFlags" +qb+))
(trap "nvnQueueBuilderSetQueuePriority" +qb+ 7)
(trap "nvnQueueBuilderSetCommandMemorySize" +qb+ #x20000)
(trap "nvnQueueBuilderSetComputeMemorySize" +qb+ #x30000)
(trap "nvnQueueBuilderSetControlMemorySize" +qb+ #x5000)
(trap "nvnQueueBuilderSetCommandFlushThreshold" +qb+ #x2000)
(trap "nvnQueueBuilderSetFlags" +qb+ 3)
(trap "nvnQueueBuilderSetQueueMemory" +qb+ #x5550000 #x60000)
(trap "nvnQueueBuilderSetPrimaryQueue" +qb+ #x777)
(trap "nvnQueueBuilderSetRayTracingMemorySize" +qb+ #x1000)
(show "queue builder set: priority, then each size (set, size), flags, memory, memory size, primary, ray tracing"
      (trap "nvnQueueBuilderGetQueuePriority" +qb+)
      (trap "nvnQueueBuilderGetCommandMemorySize" +qb+ +o+) (nr32 +o+)
      (trap "nvnQueueBuilderGetComputeMemorySize" +qb+ +o+) (nr32 +o+)
      (trap "nvnQueueBuilderGetControlMemorySize" +qb+ +o+) (nr32 +o+)
      (trap "nvnQueueBuilderGetCommandFlushThreshold" +qb+ +o+) (nr32 +o+)
      (trap "nvnQueueBuilderGetFlags" +qb+) (trap "nvnQueueBuilderGetMemory" +qb+)
      (trap "nvnQueueBuilderGetMemorySize" +qb+) (nr64 (+ +qb+ +qb-primary+))
      (trap "nvnQueueBuilderGetRayTracingMemorySize" +qb+))
(trap "nvnQueueResetMemoryUsageCounts" #x5550000)
(show "queue: error, memory used (command, control, compute, ray tracing)" (trap "nvnQueueGetError" #x5550000 +o+)
      (trap "nvnQueueGetTotalCommandMemoryUsed" #x5550000) (trap "nvnQueueGetTotalControlMemoryUsed" #x5550000)
      (trap "nvnQueueGetTotalComputeMemoryUsed" #x5550000) (trap "nvnQueueGetTotalRayTracingMemoryUsed" #x5550000))

;;; ---- the lookups ------------------------------------------------------------------------------------------

(defvar *names*
  '("nvnProgramBuilderGetDebugDataHashes" "nvnProgramBuilderGetDevice" "nvnProgramBuilderGetMaxCallableRecursionDepth"
    "nvnProgramBuilderGetMaxTraceRecursionDepth" "nvnProgramBuilderGetProgramRayTracingFlags"
    "nvnProgramBuilderGetSampleShading" "nvnProgramBuilderGetShaderCount" "nvnProgramBuilderGetShaders"
    "nvnProgramBuilderGetSubroutineLinkage" "nvnProgramBuilderGetSubroutineLinkageCount"
    "nvnProgramBuilderSetDebugDataHashes" "nvnProgramBuilderSetDefaults" "nvnProgramBuilderSetDevice"
    "nvnProgramBuilderSetMaxCallableRecursionDepth" "nvnProgramBuilderSetMaxTraceRecursionDepth"
    "nvnProgramBuilderSetProgramRayTracingFlags" "nvnProgramBuilderSetRayTracingModules"
    "nvnProgramBuilderSetSampleShading" "nvnProgramBuilderSetShaders" "nvnProgramBuilderSetSubroutineLinkage"
    "nvnProgramGetScratchBytesPerWarp" "nvnProgramGetShaderGroupHandle" "nvnProgramGetSubtileSize"
    "nvnProgramInitializeFromBuilder" "nvnProgramSetSampleShading" "nvnProgramSetShadersExt"
    "nvnProgramSetSubroutineLinkage" "nvnQueueBuilderGetCommandFlushThreshold" "nvnQueueBuilderGetCommandMemorySize"
    "nvnQueueBuilderGetComputeMemorySize" "nvnQueueBuilderGetControlMemorySize" "nvnQueueBuilderGetDevice"
    "nvnQueueBuilderGetFlags" "nvnQueueBuilderGetMemory" "nvnQueueBuilderGetMemorySize"
    "nvnQueueBuilderGetQueuePriority" "nvnQueueBuilderGetRayTracingMemorySize" "nvnQueueBuilderSetPrimaryQueue"
    "nvnQueueBuilderSetQueuePriority" "nvnQueueBuilderSetRayTracingMemorySize" "nvnQueueGetError"
    "nvnQueueGetTotalCommandMemoryUsed" "nvnQueueGetTotalComputeMemoryUsed" "nvnQueueGetTotalControlMemoryUsed"
    "nvnQueueGetTotalRayTracingMemoryUsed" "nvnQueueResetMemoryUsageCounts"))
(let ((zero (remove-if-not (lambda (n) (= (lookup n) 0)) *names*)))
  (format t "lookups: ~D names, ~D give 0~{ ~A~}~%" (length *names*) (length zero) zero))
