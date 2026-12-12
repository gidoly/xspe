;;;; svc_extra.lisp - additional Horizon SVCs (unsafe physical/insecure memory, QueryProcessMemory, interrupt events, sleep/reg).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: batch-ported SVC handlers for nx and ounce.

(in-package :sys.horizon.kernel)

(declaim (type (unsigned-byte 64) *unsafe-limit* *phys-unsafe-mapped*))
(defparameter *unsafe-limit* 0)
(defparameter *phys-unsafe-mapped* 0)

(defun svc-extra-reset ()
  "reset unsafe physical memory tracking at boot (called from info-reset)"
  (setq *unsafe-limit* 0 *phys-unsafe-mapped* 0)
  nil)

(defun vm-check-unsafe (address size)
  "check page alignment, size, non-wrap, and ASLR region bounds for unsafe/insecure mappings -> Result"
  (declare (type (unsigned-byte 64) address size))
  (cond ((/= (logand address +page-mask+) 0) rc-invalid-address)
        ((or (= size 0) (/= (logand size +page-mask+) 0)) rc-invalid-size)
        ((or (<= (wrap 64 (+ address size)) address) (not (vm-in-space address size))) rc-invalid-current-memory)
        ((or (not (vm-in-region address size +aslr-region-base+ (- +as-end+ +aslr-region-base+)))
             (vm-overlaps address size +heap-region-base+ +heap-region-size+)
             (vm-overlaps address size +alias-region-base+ +alias-region-size+))
         rc-invalid-memory-region)
        (t rc-ok)))

;; svcSetUnsafeLimit (0x4A) [UNVERIFIED]
(defsvc set-unsafe-limit
  (cond ((/= (logand limit +page-mask+) 0) rc-invalid-size)
        (t (setq *unsafe-limit* limit) rc-ok)))

;; svcMapPhysicalMemoryUnsafe (0x48) [UNVERIFIED]
(defsvc map-physical-memory-unsafe
  (let ((r (vm-check-unsafe address size)))
    (declare (type (unsigned-byte 32) r))
    (cond ((/= r rc-ok) r)
          ((or (> size *unsafe-limit*) (> *phys-unsafe-mapped* (- *unsafe-limit* size))) rc-limit-reached)
          ((not (vm-range-ok address size ms-free 0 perm-any 0 0)) rc-invalid-current-memory)
          ((= (vm-change address size 7 ms-normal perm-rw ma-all 0) 0) rc-out-of-resource)
          (t (setq *phys-unsafe-mapped* (+ *phys-unsafe-mapped* size)) rc-ok))))

;; svcUnmapPhysicalMemoryUnsafe (0x49) [UNVERIFIED]
(defsvc unmap-physical-memory-unsafe
  (let ((r (vm-check-unsafe address size)))
    (declare (type (unsigned-byte 32) r))
    (cond ((/= r rc-ok) r)
          ((not (vm-range-ok address size ms-normal 0 perm-rw ma-all 0)) rc-invalid-current-memory)
          ((= (vm-change address size 7 ms-free perm-none ma-all 0) 0) rc-out-of-resource)
          (t (host-wmem-zero address size)
             (setq *phys-unsafe-mapped* (if (>= *phys-unsafe-mapped* size) (- *phys-unsafe-mapped* size) 0))
             rc-ok))))

;; svcMapInsecureMemory (0x90) [UNVERIFIED]
(defsvc map-insecure-memory
  (let ((r (vm-check-unsafe address size)))
    (declare (type (unsigned-byte 32) r))
    (cond ((/= r rc-ok) r)
          ((not (vm-range-ok address size ms-free 0 perm-any 0 0)) rc-invalid-current-memory)
          ((= (vm-change address size 7 ms-normal perm-rw ma-all 0) 0) rc-out-of-resource)
          (t rc-ok))))

;; svcUnmapInsecureMemory (0x91) [UNVERIFIED]
(defsvc unmap-insecure-memory
  (let ((r (vm-check-unsafe address size)))
    (declare (type (unsigned-byte 32) r))
    (cond ((/= r rc-ok) r)
          ((not (vm-range-ok address size ms-normal 0 perm-rw ma-all 0)) rc-invalid-current-memory)
          ((= (vm-change address size 7 ms-free perm-none ma-all 0) 0) rc-out-of-resource)
          (t (host-wmem-zero address size) rc-ok))))

;; svcQueryProcessMemory (0x76) [UNVERIFIED]
(defsvc query-process-memory
  (cond ((not (info-process-handle-p process-handle)) rc-invalid-handle)
        ((not (vm-writable out-memory-info #x28)) rc-invalid-pointer)
        (t
         (let ((p out-memory-info))
           (declare (type (unsigned-byte 64) p))
           (if (>= address +as-end+)
               (progn (ww64 p +as-end+) (ww64 (+ p 8) (wrap 64 (- 0 +as-end+)))
                      (ww32 (+ p 16) ms-inaccessible) (ww32 (+ p 20) 0) (ww32 (+ p 24) 0))
               (let ((i (vm-index address)))
                 (declare (type (unsigned-byte 32) i))
                 (ww64 p (aref *vm-addr* i))
                 (ww64 (+ p 8) (- (vm-end i) (aref *vm-addr* i)))
                 (ww32 (+ p 16) (logand (aref *vm-state* i) #xFF))
                 (ww32 (+ p 20) (aref *vm-attr* i))
                 (ww32 (+ p 24) (aref *vm-perm* i))))
           (ww32 (+ p 28) 0) (ww32 (+ p 32) 0) (ww32 (+ p 36) 0)
           (setq out-page-info 0)
           rc-ok))))

;; svcCreateInterruptEvent (0x53) [UNVERIFIED]
(defsvc create-interrupt-event
  (cond ((< interrupt-id 0) rc-invalid-enum-value)
        ((> interrupt-type 1) rc-invalid-enum-value)
        (t (let ((h (event-give 0)))
             (declare (type (unsigned-byte 32) h))
             (if (= h 0) rc-out-of-handles (progn (setq out-read-handle h) rc-ok))))))

;; svcReadWriteRegister (0x4E) [UNVERIFIED]
(defsvc read-write-register
  (setq out-value 0)
  rc-ok)

;; svcSleepSystem (0x4D) [UNVERIFIED]
(defsvc sleep-system
  nil)
