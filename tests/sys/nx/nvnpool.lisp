;; nvnpool.lisp - the memory pool and buffer calls of src/sys/nx/nvn/pool.lisp.
;; SPDX-License-Identifier: GPL-3.0-or-later
;; The values to check by hand:
;;  - each builder getter gives back what its setter stored: device #xD0, memory, size #x10000, flags 9;
;;  - SetNativeHandleNVX clears the memory and the size, and Initialize succeeds with a GPU VA and +gmmu-page+
;;    fallback size; a non-native pool with size 0 is still refused (0); SetStorage makes the pool whole again;
;;  - the buffer's builder and buffer give the pool, the offset #x300 and the size #x80;
;;  - a virtual pool of #x3000 bytes: the request maps page 1 of it to the physical pool's offset #x1000, so its
;;    GPU address there translates to the storage + #x1000; an unmap request makes the page 0 again; a request past
;;    the pool gives false and changes nothing; the flushes and invalidates do nothing;
;;  - every name of the group resolves.
(in-package :sys.nx.nvn)

(host-wmem-reserve 39)

(defconstant +mpb+ #x1000014000)    ; a memory pool builder
(defconstant +mp+ #x1000015000)     ; the physical pool
(defconstant +vp+ #x1000015100)     ; the virtual pool
(defconstant +np+ #x1000015200)     ; a pool over a native image
(defconstant +bb+ #x1000016000)     ; a buffer builder
(defconstant +buf+ #x1000016100)    ; a buffer
(defconstant +req+ #x1000017000)    ; mapping requests
(defconstant +str+ #x1000030000)    ; the names to look up
(defconstant +mem+ #x1000100000)    ; the physical pool's storage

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
(defun request (i physical poff voff size)
  (let ((r (+ +req+ (* 40 i))))
    (nw64 r physical) (nw64 (+ r 8) poff) (nw64 (+ r 16) voff) (nw64 (+ r 24) size) (nw64 (+ r 32) 0)))

;;; ---- the memory pool builder and the pools ----------------------------------------------------------------

(nvn-memory-pool-builder-set-defaults +mpb+)
(nvn-memory-pool-builder-set-device +mpb+ #xD0)
(nvn-memory-pool-builder-set-storage +mpb+ +mem+ #x10000)
(nvn-memory-pool-builder-set-flags +mpb+ 9)
(show "pool builder: device, memory is +mem+, size, flags" (trap "nvnMemoryPoolBuilderGetDevice" +mpb+)
      (if (= (trap "nvnMemoryPoolBuilderGetMemory" +mpb+) +mem+) 1 0) (trap "nvnMemoryPoolBuilderGetSize" +mpb+)
      (trap "nvnMemoryPoolBuilderGetFlags" +mpb+))
(nvn-memory-pool-initialize +mp+ +mpb+)
(trap "nvnMemoryPoolBuilderSetNativeHandleNVX" +mpb+ 7)
(show "native handle 7: memory, size, then Initialize, pool size, has gpu"
      (trap "nvnMemoryPoolBuilderGetMemory" +mpb+)
      (trap "nvnMemoryPoolBuilderGetSize" +mpb+)
      (nvn-memory-pool-initialize +np+ +mpb+)
      (nvn-memory-pool-get-size +np+)
      (if (/= (nvn-memory-pool-get-buffer-address +np+) 0) 1 0))
(nvn-memory-pool-builder-set-storage +mpb+ 0 0)
(show "non-native size 0 Initialize" (nvn-memory-pool-initialize +np+ +mpb+))
(nvn-memory-pool-builder-set-storage +mpb+ +mem+ #x10000)
(show "SetStorage again: the size, the native handle" (trap "nvnMemoryPoolBuilderGetSize" +mpb+)
      (nr32 (+ +mpb+ +mpb-native+)))
(trap "nvnMemoryPoolFlushMappedRange" +mp+ 0 #x100)
(trap "nvnMemoryPoolInvalidateMappedRange" +mp+ 0 #x100)
(trap "nvnMemoryPoolFlushMappedRange" +mp+ #xFFFFFFFFFFFFFFF0 #x100)
(trap "nvnMemoryPoolInvalidateMappedRange" +mp+ #xFFFFFFFFFFFFFFF0 #x100)
(show "negative isize offset flush/invalidate guarded cleanly" 1)

;;; ---- the buffer -------------------------------------------------------------------------------------------

(nvn-buffer-builder-set-device +bb+ #xD0)
(nvn-buffer-builder-set-defaults +bb+)
(nvn-buffer-builder-set-storage +bb+ +mp+ #x300 #x80)
(nvn-buffer-initialize +buf+ +bb+)
(show "buffer builder: device, pool is +mp+, offset, size; buffer: pool is +mp+, offset"
      (trap "nvnBufferBuilderGetDevice" +bb+) (if (= (trap "nvnBufferBuilderGetMemoryPool" +bb+) +mp+) 1 0)
      (trap "nvnBufferBuilderGetMemoryOffset" +bb+) (trap "nvnBufferBuilderGetSize" +bb+)
      (if (= (trap "nvnBufferGetMemoryPool" +buf+) +mp+) 1 0) (trap "nvnBufferGetMemoryOffset" +buf+))
(trap "nvnBufferFlushMappedRange" +buf+ 0 #x80)
(trap "nvnBufferInvalidateMappedRange" +buf+ 0 #x80)
;; Verify sync-range callbacks: size=0 and negative offsets are no-ops; valid ranges pass exact clamped (gva, bytes)
(defparameter *t-wrote-n* 0)
(defparameter *t-wrote-gva* 0)
(defparameter *t-wrote-bytes* 0)
(defparameter *t-read-n* 0)
(defparameter *t-read-gva* 0)
(defparameter *t-read-bytes* 0)
(defun dev.gpu.nvgpu:mx-wrote (gva bytes)
  (declare (type (unsigned-byte 64) gva bytes))
  (setq *t-wrote-n* (+ *t-wrote-n* 1) *t-wrote-gva* gva *t-wrote-bytes* bytes)
  nil)
(defun dev.gpu.nvgpu:mx-before-read (gva bytes)
  (declare (type (unsigned-byte 64) gva bytes))
  (setq *t-read-n* (+ *t-read-n* 1) *t-read-gva* gva *t-read-bytes* bytes)
  nil)
(let ((pgpu (nvn-memory-pool-get-buffer-address +mp+)))
  (trap "nvnMemoryPoolFlushMappedRange" +mp+ 0 0)
  (trap "nvnMemoryPoolInvalidateMappedRange" +mp+ 0 0)
  (trap "nvnBufferFlushMappedRange" +buf+ 0 0)
  (trap "nvnBufferInvalidateMappedRange" +buf+ 0 0)
  (trap "nvnBufferFlushMappedRange" +buf+ #xFFFFFFFFFFFFFFF0 #x40)
  (show "zero-size and negative-offset sync ranges emit nothing" *t-wrote-n* *t-read-n*)
  (trap "nvnMemoryPoolFlushMappedRange" +mp+ #x100 #x200)
  (trap "nvnBufferInvalidateMappedRange" +buf+ #x10 #x200)
  (show "clamped pool flush and buffer invalidate ranges"
        *t-wrote-n* (- *t-wrote-gva* pgpu) *t-wrote-bytes*
        *t-read-n* (- *t-read-gva* pgpu) *t-read-bytes*))

;;; ---- a virtual pool ---------------------------------------------------------------------------------------

(nvn-memory-pool-builder-set-defaults +mpb+)
(nvn-memory-pool-builder-set-storage +mpb+ 0 #x3000)
(nvn-memory-pool-builder-set-flags +mpb+ #x200)
(nvn-memory-pool-initialize +vp+ +mpb+)
(defparameter *vgpu* (nvn-memory-pool-get-buffer-address +vp+))
(show "virtual page 1, before: translates to" (gmmu-translate (+ *vgpu* #x1000)))
(request 0 +mp+ #x1000 #x1000 #x1000)
(show "map: ok, page 1 is +mem+ + #x1000" (trap "nvnMemoryPoolMapVirtual" +vp+ 1 +req+)
      (if (= (gmmu-translate (+ *vgpu* #x1000)) (+ +mem+ #x1000)) 1 0))
(request 0 0 0 #x1000 #x1000)
(show "unmap: ok, page 1 translates to" (trap "nvnMemoryPoolMapVirtual" +vp+ 1 +req+)
      (gmmu-translate (+ *vgpu* #x1000)))
(request 0 +mp+ 0 #x2000 #x1000)
(request 1 +mp+ 0 #x3000 #x1000)
(show "two requests, the second past the pool: false, page 2 mapped" (trap "nvnMemoryPoolMapVirtual" +vp+ 2 +req+)
      (if (= (gmmu-translate (+ *vgpu* #x2000)) +mem+) 1 0))

;;; ---- the lookups ------------------------------------------------------------------------------------------

(defvar *names*
  '("nvnBufferBuilderGetDevice" "nvnBufferBuilderGetMemoryOffset" "nvnBufferBuilderGetMemoryPool"
    "nvnBufferBuilderGetSize" "nvnBufferFlushMappedRange" "nvnBufferGetMemoryOffset" "nvnBufferGetMemoryPool"
    "nvnBufferInvalidateMappedRange" "nvnMemoryPoolBuilderGetDevice" "nvnMemoryPoolBuilderGetFlags"
    "nvnMemoryPoolBuilderGetMemory" "nvnMemoryPoolBuilderGetSize" "nvnMemoryPoolBuilderSetNativeHandleNVX"
    "nvnMemoryPoolFlushMappedRange" "nvnMemoryPoolInvalidateMappedRange" "nvnMemoryPoolMapVirtual"))
(let ((zero (remove-if-not (lambda (n) (= (lookup n) 0)) *names*)))
  (format t "lookups: ~D names, ~D give 0~{ ~A~}~%" (length *names*) (length zero) zero))
