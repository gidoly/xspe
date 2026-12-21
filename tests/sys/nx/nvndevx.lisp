;; nvndevx.lisp - the device's handles, timestamps and hints, its command and message buffers, and the events'
;; getters (src/sys/nx/nvn/devext.lisp), each called through its hook's trap.
;; SPDX-License-Identifier: GPL-3.0-or-later
;; The values to check by hand:
;;  - a texel fetch handle is the id with bit 32 set; id -1 gives all ones;
;;  - a uniform buffer's handle of 0x100 bytes at 0x12340 is 0x10 << 45 | 0x1234; 0x101 bytes round up to 0x11;
;;  - a counter of 384000 + 192 ticks is 625000 + 312 ns (192 * 625 / 384 = 312.5, rounded down);
;;  - each fast clear value is taken (1); the acceleration structure's three sizes are 0x10000;
;;  - a device command buffer and a device message buffer keep their fields, and SetDefaults keeps the device only;
;;    a negative offset reads back as its 64-bit or 32-bit pattern;
;;  - the event builder and the event give back the pool and the offset that SetStorage gave.
(in-package :sys.nx.nvn)

(t-reset)

(defun put-name (at s)
  (dotimes (i (length s)) (nw8 (+ at i) (char-code (char s i))))
  (nw8 (+ at (length s)) 0)
  at)
(defun lookup (name) (nvn-device-get-proc-address 0 (put-name (+ +t-obj-base+ #xF000) name)))
(defun trap (name &rest args)
  "call the stub that NAME's lookup gave, with ARGS in X0.., from 0x400000 -> X0"
  (let ((cpu (make-a64)) (stub (lookup name)))
    (loop for a in args for i from 0 do (setf (aref (a64-x cpu) i) a))
    (setf (aref (a64-x cpu) 30) #x400000)
    (hook-trap cpu (ldb (byte 16 5) (nr32 stub)))
    (aref (a64-x cpu) 0)))
(defun nvn (name &rest args) (apply #'trap (concatenate 'string "nvn" name) args))

(let* ((objs (t-setup-basic))
       (dev (first objs))
       (mp (second objs))
       (counter (+ +t-obj-base+ #x800))
       (outs (+ +t-obj-base+ #x840))
       (b (+ +t-obj-base+ #x900))
       (eb (+ +t-obj-base+ #x980))
       (e (+ +t-obj-base+ #x9C0))
       (off (+ +t-obj-base+ #xA00)))
  (t-check "texel fetch handles"
           (list (nvn "DeviceGetTexelFetchHandle" dev 5) (nvn "DeviceGetTexelFetchHandle" dev #xFFFFFFFF))
           (list #x100000005 #xFFFFFFFFFFFFFFFF))
  (t-check "uniform buffer handles"
           (list (nvn "DeviceGetUniformBufferHandle" dev #x12340 #x100)
                 (nvn "DeviceGetUniformBufferHandle" dev #x12340 #x101))
           (list (logior (ash #x10 45) #x1234) (logior (ash #x11 45) #x1234)))
  (nw64 counter 0)
  (nw64 (+ counter 8) (+ 384000 192))
  (t-check "timestamp in ns" (nvn "DeviceGetTimestampInNanoseconds" dev counter) 625312)
  (t-check "fast clears taken"
           (list (nvn "DeviceRegisterFastClearColor" dev counter 1) (nvn "DeviceRegisterFastClearColori" dev counter 1)
                 (nvn "DeviceRegisterFastClearColorui" dev counter 1) (nvn "DeviceRegisterFastClearDepth" dev 0)
                 (nvn "DeviceRegisterFastClearStencil" dev 0))
           '(1 1 1 1 1))
  (nvn "DeviceSetIntermediateShaderCache" dev 1)
  (nvn "DeviceFinalizeCommandHandle" dev #x1234)
  (nvn "DeviceCalculateAccelerationStructureMemoryRequirements" dev 0 outs (+ outs 8) (+ outs 16))
  (t-check "acceleration structure sizes" (list (nr64 outs) (nr64 (+ outs 8)) (nr64 (+ outs 16)))
           '(#x10000 #x10000 #x10000))

  ;; a device command buffer
  (dotimes (i 6) (nw64 (+ b (* 8 i)) #xAAAAAAAAAAAAAAAA))
  (nvn "DeviceCommandBufferSetDevice" b dev)
  (nvn "DeviceCommandBufferSetDefaults" b)
  (t-check "device command buffer defaults" (loop for i below 6 collect (nr64 (+ b (* 8 i))))
           (list dev 0 0 0 0 0))
  (nvn "DeviceCommandBufferSetStorage" b mp #xFFFFFFFFFFFFFFF0 #x8000)
  (nvn "DeviceCommandBufferSetCommandMemorySize" b #x4000)
  (nvn "DeviceCommandBufferSetComputeMemorySize" b #x2000)
  (t-check "device command buffer fields" (loop for i below 6 collect (nr64 (+ b (* 8 i))))
           (list dev mp #xFFFFFFFFFFFFFFF0 #x8000 #x4000 #x2000))

  ;; a device message buffer
  (dotimes (i 5) (nw64 (+ b (* 8 i)) #xAAAAAAAAAAAAAAAA))
  (nvn "DeviceMessageBufferSetDevice" b dev)
  (nvn "DeviceMessageBufferSetDefaults" b)
  (t-check "device message buffer defaults" (loop for i below 5 collect (nr64 (+ b (* 8 i))))
           (list dev 0 0 0 0))
  (nvn "DeviceMessageBufferSetStorage" b mp #xFFFFFFFC #x100)
  (nw64 (+ b 24) 7)
  (nw64 (+ b 32) 9)
  (t-check "device message buffer fields" (list (nr64 (+ b 8)) (nr32 (+ b 16)) (nr32 (+ b 20)) (nr64 (+ b 24)))
           (list mp #xFFFFFFFC #x100 7))
  (nvn "DeviceMessageBufferEndMessages" b)
  (t-check "device message buffer ended" (list (nr64 (+ b 24)) (nr64 (+ b 32))) '(0 0))

  ;; the events' getters
  (nvn-event-builder-set-defaults eb)
  (nvn-event-builder-set-storage eb mp #x3000)
  (nw64 off 0)
  (t-check "event builder: pool, offset, storage"
           (list (= (nvn "EventBuilderGetMemoryPool" eb) mp) (nvn "EventBuilderGetMemoryOffset" eb)
                 (= (nvn "EventBuilderGetStorage" eb off) mp) (nr64 off))
           '(t #x3000 t #x3000))
  (nvn-event-initialize e eb)
  (t-check "event: pool, offset" (list (= (nvn "EventGetMemoryPool" e) mp) (nvn "EventGetMemoryOffset" e))
           '(t #x3000))

  ;; null-pointer guards
  (t-check "null counter timestamp returns 0" (nvn "DeviceGetTimestampInNanoseconds" dev 0) 0)
  (nw64 outs 0) (nw64 (+ outs 8) 0) (nw64 (+ outs 16) 0)
  (nvn "DeviceCalculateAccelerationStructureMemoryRequirements" dev 0 outs 0 (+ outs 16))
  (t-check "partial-null accel sizes write only non-null outputs"
           (list (nr64 outs) (nr64 (+ outs 8)) (nr64 (+ outs 16)))
           '(#x10000 0 #x10000))
  (nvn "DeviceCommandBufferSetDefaults" 0)
  (nvn "DeviceMessageBufferSetDefaults" 0)
  (t-check "event builder/event null getters return 0"
           (list (nvn "EventBuilderGetMemoryPool" 0)
                 (nvn "EventBuilderGetMemoryOffset" 0)
                 (nvn "EventBuilderGetStorage" 0 off)
                 (= (nvn "EventBuilderGetStorage" eb 0) mp)
                 (nvn "EventGetMemoryPool" 0)
                 (nvn "EventGetMemoryOffset" 0))
           '(0 0 0 t 0 0)))
