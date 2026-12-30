;;;; svc_extra.lisp - additional Horizon SVCs (unsafe physical/insecure memory, QueryProcessMemory, interrupt events, sleep/reg).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; svcReadWriteRegister and svcSleepSystem remain UNVERIFIED; other handlers tested by horizon_kern_fs_ldr_batch.

(in-package :os.horizon.kernel)

(defconstant +rwreg-max+ 64)
(defconstant +irq-ev-max+ 32)
(defconstant +das-max+ 16)
(defconstant +das-map-max+ 64)

(declaim (type (unsigned-byte 64) *unsafe-limit* *phys-unsafe-mapped* *smc-rng-state*)
         (type (unsigned-byte 32) *rwreg-n*)
         (type (simple-array (unsigned-byte 64) (64)) *rwreg-addr*)
         (type (simple-array (unsigned-byte 32) (64)) *rwreg-val*)
         (type (simple-array (signed-byte 32) (32)) *irq-ev-id*)
         (type (simple-array (unsigned-byte 32) (32)) *irq-ev-slot*)
         (type (simple-array (unsigned-byte 8) (16)) *das-used*)
         (type (simple-array (unsigned-byte 64) (16)) *das-base* *das-size* *das-devs*)
         (type (simple-array (unsigned-byte 8) (64)) *das-map-used*)
         (type (simple-array (unsigned-byte 32) (64)) *das-map-das* *das-map-perm*)
         (type (simple-array (unsigned-byte 64) (64)) *das-map-proc* *das-map-dev* *das-map-size*))
(defparameter *unsafe-limit* 0)
(defparameter *phys-unsafe-mapped* 0)
(defparameter *smc-rng-state* #x243F6A8885A308D3)
(defparameter *rwreg-n* 0)
(defparameter *rwreg-addr* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *rwreg-val* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *irq-ev-id* (make-array 32 :element-type '(signed-byte 32) :initial-element -1))
(defparameter *irq-ev-slot* (make-array 32 :element-type '(unsigned-byte 32) :initial-element event-max))
(defparameter *das-used* (make-array 16 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *das-base* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *das-size* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *das-devs* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *das-map-used* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *das-map-das* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *das-map-perm* (make-array 64 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *das-map-proc* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *das-map-dev* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *das-map-size* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))

(defun svc-extra-reset ()
  "reset unsafe physical memory, shadow register, interrupt event, DAS, and SMC state at boot (called from info-reset)"
  (setq *unsafe-limit* 0 *phys-unsafe-mapped* 0 *rwreg-n* 0 *smc-rng-state* #x243F6A8885A308D3)
  (dotimes (i +rwreg-max+) (setf (aref *rwreg-addr* i) 0 (aref *rwreg-val* i) 0))
  (dotimes (i +irq-ev-max+) (setf (aref *irq-ev-id* i) -1 (aref *irq-ev-slot* i) event-max))
  (dotimes (i +das-max+) (setf (aref *das-used* i) 0 (aref *das-base* i) 0 (aref *das-size* i) 0 (aref *das-devs* i) 0))
  (dotimes (i +das-map-max+)
    (setf (aref *das-map-used* i) 0 (aref *das-map-das* i) 0 (aref *das-map-perm* i) 0
          (aref *das-map-proc* i) 0 (aref *das-map-dev* i) 0 (aref *das-map-size* i) 0))
  nil)

(defun vm-check-unsafe (address size)
  "check page alignment, size, non-wrap, and ASLR region bounds for unsafe/insecure mappings -> Result"
  (declare (type (unsigned-byte 64) address size))
  (cond ((/= (logand address +page-mask+) 0) rc-invalid-address)
        ((or (= size 0) (/= (logand size +page-mask+) 0)) rc-invalid-size)
        ((or (<= (wrap 64 (+ address size)) address) (not (vm-in-space address size))) rc-invalid-current-memory)
        ((or (not (vm-in-region address size (aspace-aslr-base) (aspace-aslr-size)))
             (vm-overlaps address size (aspace-heap-base) (aspace-heap-size))
             (vm-overlaps address size (aspace-alias-base) (aspace-alias-size))
             (and (/= (aspace-stack-size) 0) (vm-overlaps address size (aspace-stack-base) (aspace-stack-size))))
         rc-invalid-memory-region)
        (t rc-ok)))

;; svcSetUnsafeLimit (0x4A)
(defsvc set-unsafe-limit
  (cond ((or (/= (logand limit +page-mask+) 0) (> limit (aspace-end))) rc-invalid-size)
        ((< limit *phys-unsafe-mapped*) rc-invalid-state)
        (t (setq *unsafe-limit* limit) rc-ok)))

;; svcMapPhysicalMemoryUnsafe (0x48)
(defsvc map-physical-memory-unsafe
  (let ((r (vm-check-unsafe address size)))
    (declare (type (unsigned-byte 32) r))
    (cond ((/= r rc-ok) r)
          ((or (> size *unsafe-limit*) (> *phys-unsafe-mapped* (- *unsafe-limit* size))) rc-limit-reached)
          ((not (vm-range-ok address size ms-free 0 perm-any 0 0)) rc-invalid-current-memory)
          ((= (vm-change address size 7 ms-normal perm-rw ma-all 0) 0) rc-out-of-resource)
          (t (setq *phys-unsafe-mapped* (+ *phys-unsafe-mapped* size)) rc-ok))))

;; svcUnmapPhysicalMemoryUnsafe (0x49)
(defsvc unmap-physical-memory-unsafe
  (let ((r (vm-check-unsafe address size)))
    (declare (type (unsigned-byte 32) r))
    (cond ((/= r rc-ok) r)
          ((not (vm-range-ok address size ms-normal 0 perm-rw ma-all 0)) rc-invalid-current-memory)
          (t (with-vm-unmap-quiesce
               (if (= (vm-change address size 7 ms-free perm-none ma-all 0) 0)
                   rc-out-of-resource
                   (progn (host-wmem-zero address size)
                          (setq *phys-unsafe-mapped* (if (>= *phys-unsafe-mapped* size) (- *phys-unsafe-mapped* size) 0))
                          rc-ok)))))))

;; svcMapInsecureMemory (0x90)
(defsvc map-insecure-memory
  (let ((r (vm-check-unsafe address size)))
    (declare (type (unsigned-byte 32) r))
    (cond ((/= r rc-ok) r)
          ((not (vm-range-ok address size ms-free 0 perm-any 0 0)) rc-invalid-current-memory)
          ((= (vm-change address size 7 ms-normal perm-rw ma-all 0) 0) rc-out-of-resource)
          (t rc-ok))))

;; svcUnmapInsecureMemory (0x91)
(defsvc unmap-insecure-memory
  (let ((r (vm-check-unsafe address size)))
    (declare (type (unsigned-byte 32) r))
    (cond ((/= r rc-ok) r)
          ((not (vm-range-ok address size ms-normal 0 perm-rw ma-all 0)) rc-invalid-current-memory)
          (t (with-vm-unmap-quiesce
               (if (= (vm-change address size 7 ms-free perm-none ma-all 0) 0)
                   rc-out-of-resource
                   (progn (host-wmem-zero address size) rc-ok)))))))

;; svcQueryProcessMemory (0x76)
(defsvc query-process-memory
  (cond ((not (info-process-handle-p process-handle)) rc-invalid-handle)
        ((not (vm-writable out-memory-info #x28)) rc-invalid-pointer)
        (t
         (let ((p out-memory-info) (as-end (aspace-end)))
           (declare (type (unsigned-byte 64) p as-end))
           (if (>= address as-end)
               (progn (ww64 p as-end) (ww64 (+ p 8) (wrap 64 (- 0 as-end)))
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

(defun irq-event-reclaim ()
  "drop interrupt-event entries whose readable event slot has no live references"
  (dotimes (i +irq-ev-max+)
    (let ((s (aref *irq-ev-slot* i)))
      (declare (type (unsigned-byte 32) s))
      (when (and (< s event-max) (= (aref *ev-refs* s) 0))
        (setf (aref *irq-ev-id* i) -1 (aref *irq-ev-slot* i) event-max))))
  nil)

(defun irq-event-signal (interrupt-id)
  "signal the event registered for INTERRUPT-ID if active -> 1 if signaled, else 0 (UNVERIFIED)"
  (declare (type (signed-byte 32) interrupt-id))
  (irq-event-reclaim)
  (dotimes (i +irq-ev-max+ 0)
    (when (and (= (aref *irq-ev-id* i) interrupt-id) (< (aref *irq-ev-slot* i) event-max))
      (event-signal (aref *irq-ev-slot* i))
      (return 1))))

;; svcCreateInterruptEvent (0x53, UNVERIFIED active-ID uniqueness tracking)
(defsvc create-interrupt-event
  (cond ((< interrupt-id 0) rc-invalid-enum-value)
        ((> interrupt-type 1) rc-invalid-enum-value)
        (t
         (irq-event-reclaim)
         (let ((dup 0) (free +irq-ev-max+))
           (declare (type (unsigned-byte 32) dup free))
           (dotimes (i +irq-ev-max+)
             (cond ((= (aref *irq-ev-id* i) interrupt-id) (setq dup 1))
                   ((and (= free +irq-ev-max+) (= (aref *irq-ev-id* i) -1)) (setq free i))))
           (cond ((= dup 1) rc-busy)
                 ((= free +irq-ev-max+) rc-out-of-resource)
                 (t (let ((e (event-new 0)))
                      (declare (type (unsigned-byte 32) e))
                      (if (= e event-max)
                          rc-out-of-resource
                          (let ((h (event-new-handle e)))
                            (declare (type (unsigned-byte 32) h))
                            (event-unref e)
                            (if (= h 0)
                                rc-out-of-handles
                                (progn (setf (aref *irq-ev-id* free) interrupt-id (aref *irq-ev-slot* free) e)
                                       (setq out-read-handle h)
                                       rc-ok)))))))))))

;; svcQueryIoMapping (0x55, UNVERIFIED Switch 1 T210 IRAM/MMIO aperture mapping)
(defsvc query-io-mapping
  (cond ((/= (logand physical-address +page-mask+) 0) rc-invalid-address)
        ((or (= size 0) (/= (logand size +page-mask+) 0)) rc-invalid-size)
        ((<= (wrap 64 (+ physical-address size)) physical-address) rc-invalid-memory-region)
        ((and (>= physical-address #x40000000) (<= (+ physical-address size) #x40040000))
         (setq out-address (+ +kern-region-base+ #x04000000 (- physical-address #x40000000))
               out-size size)
         rc-ok)
        ((and (>= physical-address #x50000000) (<= (+ physical-address size) #x80000000))
         (setq out-address (+ +kern-region-base+ #x08000000 (- physical-address #x50000000))
               out-size size)
         rc-ok)
        (t rc-not-found)))

;; svcReadWriteRegister (0x4E, UNVERIFIED shadow MMIO RMW)
(defsvc read-write-register
  (cond ((/= (logand address 3) 0) rc-invalid-address)
        (t
         (let ((found +rwreg-max+))
           (declare (type (unsigned-byte 32) found))
           (dotimes (i *rwreg-n*)
             (when (= (aref *rwreg-addr* i) address)
               (setq found i)
               (return)))
           (if (< found +rwreg-max+)
               (let* ((old (aref *rwreg-val* found))
                      (new (logior (logand old (wrap 32 (lognot mask))) (logand value mask))))
                 (declare (type (unsigned-byte 32) old new))
                 (setf (aref *rwreg-val* found) new)
                 (setq out-value old)
                 rc-ok)
               (if (>= *rwreg-n* +rwreg-max+)
                   rc-out-of-resource
                   (let ((idx *rwreg-n*))
                     (declare (type (unsigned-byte 32) idx))
                     (setf (aref *rwreg-addr* idx) address
                           (aref *rwreg-val* idx) (logand value mask)
                           *rwreg-n* (+ idx 1))
                     (setq out-value 0)
                     rc-ok)))))))

;; svcSleepSystem (0x4D) [UNVERIFIED]
(defsvc sleep-system
  nil)

;; svcQueryPhysicalAddress (0x54, UNVERIFIED synthetic PA backed by mapped vmem block)
(defsvc query-physical-address
  (cond ((not (vm-in-space address 1)) rc-invalid-current-memory)
        (t
         (let* ((i (vm-index address))
                (st (logand (aref *vm-state* i) #xFF)))
           (declare (type (unsigned-byte 32) i st))
           (if (or (= st ms-free) (= st ms-inaccessible))
               rc-invalid-current-memory
               (let* ((base (aref *vm-addr* i))
                      (sz (- (vm-end i) base))
                      (pa (+ #x80000000 (logand base #x7FFFFFFF))))
                 (declare (type (unsigned-byte 64) base sz pa))
                 (setq out-info pa)
                 (if (proc32-p)
                     (progn (k-set-reg *thr-current* 3 base)
                            (k-set-reg *thr-current* 4 sz))
                     (setf (aref (a64-x cpu) 2) base
                           (aref (a64-x cpu) 3) sz))
                 rc-ok))))))

;;; ---- DeviceAddressSpace (0x56..0x5A, 0x5C, UNVERIFIED) -----------------------------------------

(defun das-unref (slot)
  "free device address space SLOT and its active mappings on handle close"
  (declare (type (unsigned-byte 32) slot))
  (when (< slot +das-max+)
    (setf (aref *das-used* slot) 0 (aref *das-base* slot) 0 (aref *das-size* slot) 0 (aref *das-devs* slot) 0)
    (dotimes (i +das-map-max+)
      (when (and (= (aref *das-map-used* i) 1) (= (aref *das-map-das* i) slot))
        (setf (aref *das-map-used* i) 0 (aref *das-map-das* i) 0 (aref *das-map-perm* i) 0
              (aref *das-map-proc* i) 0 (aref *das-map-dev* i) 0 (aref *das-map-size* i) 0))))
  nil)

(defun das-in-bounds-p (slot dev-addr size)
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) dev-addr size))
  (let ((base (aref *das-base* slot))
        (limit (+ (aref *das-base* slot) (aref *das-size* slot))))
    (declare (type (unsigned-byte 64) base limit))
    (and (>= dev-addr base) (<= (+ dev-addr size) limit))))

(defun das-proc-mapped-p (a size)
  "true iff every block in [A, A + SIZE) is mapped (neither ms-free nor ms-inaccessible)"
  (declare (type (unsigned-byte 64) a size))
  (when (vm-in-space a size)
    (let ((i (vm-index a)) (end (+ a size)) (ok t))
      (declare (type (unsigned-byte 32) i) (type (unsigned-byte 64) end))
      (loop while (and ok (< i *vm-count*) (< (aref *vm-addr* i) end)) do
        (let ((st (logand (aref *vm-state* i) #xFF)))
          (declare (type (unsigned-byte 32) st))
          (when (or (= st ms-free) (= st ms-inaccessible)) (setq ok nil)))
        (setq i (+ i 1)))
      ok)))

(defun das-map-impl (das-handle process-handle process-address size device-address option check-overlap)
  "shared implementation for MapDeviceAddressSpaceByForce (0x59) and MapDeviceAddressSpaceAligned (0x5A)"
  (declare (type (unsigned-byte 32) das-handle process-handle option)
           (type (unsigned-byte 64) process-address size device-address))
  (let ((slot (handle-object das-handle handle-das))
        (perm (logand option 3))
        (hi (ldb (byte 14 2) option))
        (flags (ldb (byte 16 16) option)))
    (declare (type (unsigned-byte 32) slot perm hi flags))
    (cond ((= slot handle-none) rc-invalid-handle)
          ((not (info-process-handle-p process-handle)) rc-invalid-handle)
          ((/= (logand (logior process-address device-address) +page-mask+) 0) rc-invalid-address)
          ((or (= size 0) (/= (logand size +page-mask+) 0)) rc-invalid-size)
          ((or (<= (wrap 64 (+ process-address size)) process-address)
               (<= (wrap 64 (+ device-address size)) device-address))
           rc-invalid-current-memory)
          ((or (= perm 0) (/= hi 0)) rc-invalid-new-memory-permission)
          ((> flags 1) rc-invalid-enum-value)
          ((not (das-in-bounds-p slot device-address size)) rc-invalid-memory-region)
          ((not (das-proc-mapped-p process-address size)) rc-invalid-current-memory)
          ((and check-overlap
                (dotimes (i +das-map-max+ nil)
                  (when (and (= (aref *das-map-used* i) 1)
                             (= (aref *das-map-das* i) slot)
                             (vm-overlaps device-address size (aref *das-map-dev* i) (aref *das-map-size* i)))
                    (return t))))
           rc-invalid-memory-region)
          (t
           (let ((free +das-map-max+))
             (declare (type (unsigned-byte 32) free))
             (dotimes (i +das-map-max+)
               (when (= (aref *das-map-used* i) 0) (setq free i) (return)))
             (if (= free +das-map-max+)
                 rc-out-of-resource
                 (progn
                   (setf (aref *das-map-used* free) 1 (aref *das-map-das* free) slot
                         (aref *das-map-perm* free) perm (aref *das-map-proc* free) process-address
                         (aref *das-map-dev* free) device-address (aref *das-map-size* free) size)
                   rc-ok)))))))

;; svcCreateDeviceAddressSpace (0x56, UNVERIFIED)
(defsvc create-device-address-space
  (cond ((/= (logand das-address +page-mask+) 0) rc-invalid-address)
        ((or (= das-size 0) (/= (logand das-size +page-mask+) 0)) rc-invalid-size)
        ((<= (wrap 64 (+ das-address das-size)) das-address) rc-invalid-memory-region)
        (t
         (let ((slot +das-max+))
           (declare (type (unsigned-byte 32) slot))
           (dotimes (i +das-max+)
             (when (= (aref *das-used* i) 0) (setq slot i) (return)))
           (if (= slot +das-max+)
               rc-out-of-resource
               (let ((h (handle-new-kind handle-das slot)))
                 (declare (type (unsigned-byte 32) h))
                 (if (= h 0)
                     rc-out-of-handles
                     (progn
                       (setf (aref *das-used* slot) 1 (aref *das-base* slot) das-address
                             (aref *das-size* slot) das-size (aref *das-devs* slot) 0)
                       (setq out-handle h)
                       rc-ok))))))))

;; svcAttachDeviceAddressSpace (0x57, UNVERIFIED)
(defsvc attach-device-address-space
  (let ((slot (handle-object das-handle handle-das)))
    (declare (type (unsigned-byte 32) slot))
    (cond ((= slot handle-none) rc-invalid-handle)
          ((or (= device-name 0) (>= device-name 64)) rc-invalid-enum-value)
          ((logbitp device-name (aref *das-devs* slot)) rc-busy)
          (t (setf (aref *das-devs* slot) (logior (aref *das-devs* slot) (ash 1 device-name)))
             rc-ok))))

;; svcDetachDeviceAddressSpace (0x58, UNVERIFIED)
(defsvc detach-device-address-space
  (let ((slot (handle-object das-handle handle-das)))
    (declare (type (unsigned-byte 32) slot))
    (cond ((= slot handle-none) rc-invalid-handle)
          ((or (= device-name 0) (>= device-name 64)) rc-invalid-enum-value)
          ((not (logbitp device-name (aref *das-devs* slot))) rc-not-found)
          (t (setf (aref *das-devs* slot) (logand (aref *das-devs* slot) (wrap 64 (lognot (ash 1 device-name)))))
             rc-ok))))

;; svcMapDeviceAddressSpaceByForce (0x59, UNVERIFIED)
(defsvc map-device-address-space-by-force
  (das-map-impl das-handle process-handle process-address size device-address option nil))

;; svcMapDeviceAddressSpaceAligned (0x5A, UNVERIFIED)
(defsvc map-device-address-space-aligned
  (das-map-impl das-handle process-handle process-address size device-address option t))

;; svcUnmapDeviceAddressSpace (0x5C, UNVERIFIED)
(defsvc unmap-device-address-space
  (let ((slot (handle-object das-handle handle-das)))
    (declare (type (unsigned-byte 32) slot))
    (cond ((= slot handle-none) rc-invalid-handle)
          ((not (info-process-handle-p process-handle)) rc-invalid-handle)
          ((/= (logand (logior process-address device-address) +page-mask+) 0) rc-invalid-address)
          ((or (= size 0) (/= (logand size +page-mask+) 0)) rc-invalid-size)
          ((or (<= (wrap 64 (+ process-address size)) process-address)
               (<= (wrap 64 (+ device-address size)) device-address))
           rc-invalid-current-memory)
          ((not (das-in-bounds-p slot device-address size)) rc-invalid-memory-region)
          (t
           (let ((found +das-map-max+))
             (declare (type (unsigned-byte 32) found))
             (dotimes (i +das-map-max+)
               (when (and (= (aref *das-map-used* i) 1)
                          (= (aref *das-map-das* i) slot)
                          (= (aref *das-map-proc* i) process-address)
                          (= (aref *das-map-dev* i) device-address)
                          (= (aref *das-map-size* i) size))
                 (setq found i)
                 (return)))
             (if (= found +das-map-max+)
                 rc-invalid-current-memory
                 (progn
                   (setf (aref *das-map-used* found) 0 (aref *das-map-das* found) 0 (aref *das-map-perm* found) 0
                         (aref *das-map-proc* found) 0 (aref *das-map-dev* found) 0 (aref *das-map-size* found) 0)
                   rc-ok)))))))

;; svcGetProcessList (0x65, UNVERIFIED single-process HLE list)
(defsvc get-process-list
  (cond ((or (< max-out-count 0) (> max-out-count #x10000)) rc-out-of-range)
        ((= max-out-count 0) (setq out-num-processes 1) rc-ok)
        ((not (vm-writable out-process-ids (* 8 max-out-count))) rc-invalid-pointer)
        (t (ww64 out-process-ids #x51)
           (setq out-num-processes 1)
           rc-ok)))

;; svcCallSecureMonitor (0x7F, UNVERIFIED Exosphere SMC subset; direct defun avoids 512-bit aggregate arg LDB)
(defun smc-next-u64 ()
  (let* ((s (wrap 64 (+ *smc-rng-state* #x9E3779B97F4A7C15)))
         (z (wrap 64 (* (logxor s (ash s -30)) #xBF58476D1CE4E5B9)))
         (z2 (wrap 64 (* (logxor z (ash z -27)) #x94D049BB133111EB))))
    (declare (type (unsigned-byte 64) s z z2))
    (setq *smc-rng-state* s)
    (logxor z2 (ash z2 -31))))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq *kernel-svcs* (cons (cons #x7F 'svc-call-secure-monitor) (remove #x7F *kernel-svcs* :key #'car))))

(defun svc-call-secure-monitor (cpu)
  "svcCallSecureMonitor (#x7F) minimal Exosphere SMC subset (UNVERIFIED)"
  (declare (type a64 cpu) (ignorable cpu))
  (let* ((me *thr-current*)
         (fn (k-reg me 0))
         (a1 (k-reg me 1)))
    (declare (type (unsigned-byte 32) me) (type (unsigned-byte 64) fn a1))
    (cond ((= fn #xC3000002)                             ; smcGetConfig
           (case (wrap 32 a1)
             (0 (k-set-reg me 0 0) (k-set-reg me 1 0))          ; DisableProgramVerification
             (1 (k-set-reg me 0 0) (k-set-reg me 1 0))          ; SecurityEngineInterruptNumber (unused)
             (2 (k-set-reg me 0 0) (k-set-reg me 1 0))          ; DramId (Erista 4GiB)
             (4 (k-set-reg me 0 0) (k-set-reg me 1 0))          ; CurrentPackage2Hash / Reserved
             (5 (k-set-reg me 0 0) (k-set-reg me 1 1))          ; MemoryMode
             (6 (k-set-reg me 0 0) (k-set-reg me 1 0))          ; HardwareType (0 = Icosa)
             (7 (k-set-reg me 0 0) (k-set-reg me 1 0))          ; IsRecoveryBoot
             (8 (k-set-reg me 0 0) (k-set-reg me 1 1))          ; IsRetail
             (9 (k-set-reg me 0 0) (k-set-reg me 1 0))          ; IsDevelopmentFunctionEnabled
             (11 (k-set-reg me 0 0) (k-set-reg me 1 0))         ; BootReason
             (13 (k-set-reg me 0 0) (k-set-reg me 1 0))         ; IsDebugMode
             (65000 (k-set-reg me 0 0) (k-set-reg me 1 #x01090000)) ; ExosphereApiVersion / target fw
             (65001 (k-set-reg me 0 0) (k-set-reg me 1 #x0001070000000000)) ; ExosphereApiVersion (1.7.0)
             (t (k-set-reg me 0 2))))
          ((or (= fn #xC3000006) (= fn #xC3000404))    ; smcGetRandomBytes / smcGenerateRandomBytes
           (if (> a1 56)
               (k-set-reg me 0 2)
               (progn
                 (k-set-reg me 0 0)
                 (let ((words (ceiling a1 8)))
                   (dotimes (i 7)
                     (k-set-reg me (+ 1 i) (if (< i words) (smc-next-u64) 0)))))))
          (t (k-set-reg me 0 1))))
  nil)
