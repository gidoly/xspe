;;;; info.lisp - svcGetInfo: the process's regions and memory, from the machine's parameters.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; GetInfo (Switchbrew "SVC", InfoType) answers what a program asks of its
;;;; process and of the system. The ids, their checks and their order and the
;;;; values are those of [SCARLETNX] src/nx/hle/svc/svc_mem.c (svc_get_info,
;;;; process_info, after Eden's svc_info.cpp) and svc.c (get_info: 9 and
;;;; 0xF0000001), with the machine's constants (params.lisp,
;;;; XSPE_HORIZON_PARAMS).
;;;;
;;;; The ids that ask of the process: a subtype other than 0 is
;;;; InvalidEnumValue, then a handle other than the process's (its
;;;; pseudo-handle, or a handle that 0xF0000001 gave) is InvalidHandle.
;;;;
;;;;   0, 1    the core mask 0xF and the priority mask (4 to 63), the
;;;;           process's defaults before an NPDM says (thread.lisp)
;;;;   2, 3    the alias region's address and size
;;;;   4, 5    the heap region's address and size
;;;;   6       the total memory: the application pool, at most the heap
;;;;           region's size (svc_mem.c, reach)
;;;;   7       the memory the process uses: its modules, its main stack,
;;;;           its heap and its system resource (vmem.lisp's account,
;;;;           svc_mem.c's used_memory)
;;;;   12, 13  the ASLR region's address and size: what the program may map in
;;;;   14, 15  the stack region's address and size
;;;;   16      the system resource size of the NPDM
;;;;   17      the system resource used: the page tables that the memory
;;;;           past it would take (a 512th, in 64 KiB), at most 16
;;;;   18      the program id of the NPDM's ACI
;;;;   20      the process's local region: a page of its own (Locked, RW,
;;;;           as the TLS blocks), past the TLS blocks, mapped at the first ask
;;;;   21      6 less the system resource size
;;;;   22      7 less the system resource size
;;;;   23      IsApplication: 1
;;;;   24      the threads the process may still make: 96 less the live ones
;;;;   28      the alias region's extra size: 0
;;;;   29-32   the remote region and its allocations: 0, none here
;;;;   33      the page size: 0x1000
;;;;   36      the address space's size: 13's
;;;;   37, 38  the shadow stack region: 0, the NPDM enables none
;;;;
;;;; The ids that ask of the system or a thread:
;;;;
;;;;   8       DebuggerAttached: 0
;;;;   9       ResourceLimit: a handle to the process's resource limit
;;;;           (kind handle-reslimit) for no handle and subtype 0
;;;;   10      IdleTickCount: 0, for a core (0 to 3) or -1, no handle
;;;;   11      RandomEntropy (below)
;;;;   19      InitialProcessIdRange: 1 (subtype 0) and 0x50 (subtype 1)
;;;;   25, 0xF0000002  ThreadTickCount: the system tick, for the thread that
;;;;           the handle names (0xFFFF8000 too) and a core or -1; no
;;;;           thread's CPU time is kept, as ScarletNX
;;;;   26      IsSvcPermitted: 1, for subtype 0x36 (SynchronizePreemptionState)
;;;;   0xF0000001  the current process: a handle to it (kind handle-process),
;;;;           for no handle and subtype 0
;;;;
;;;; Another id is InvalidEnumValue, as ScarletNX answers it (said, 16
;;;; times at most).

(in-package :os.horizon.kernel)

(defconstant +pseudo-process+ #xFFFF8001)       ; the calling process

(defconstant handle-process 6)   ; the handle kind: the process (GetInfo 0xF0000001)
(defconstant handle-reslimit 7)  ; the handle kind: the process's resource limit (GetInfo 9)
(defconstant +local-region+ (+ +tls-base+ #x20000)) ; GetInfo 20's page: past the 256 TLS blocks

(defconstant +reslimit-custom-max+ 8)
(declaim (type (unsigned-byte 8) *info-local-made* *process-activity* *reslimit-next*)
         (type (unsigned-byte 32) *info-said*)
         (type (simple-array (unsigned-byte 64) (40)) *reslimit-limits*))
(defparameter *info-local-made* 0)
(defparameter *process-activity* 0)
(defparameter *reslimit-next* 1)
(defparameter *info-said* 0)
(defparameter *reslimit-limits* (make-array 40 :element-type '(unsigned-byte 64) :initial-element 0))

(declaim (notinline svc-extra-reset svc-debug-reset))
(defun svc-extra-reset () nil)
(defun svc-debug-reset () nil)

(defun info-known-p (id)
  "1 when ID asks of the process (a subtype 0 and the process's handle), else 0"
  (declare (type (unsigned-byte 32) id))
  (case id ((0 1 2 3 4 5 6 7 12 13 14 15 16 17 18 20 21 22 23 24 28 29 30 31 32 33 36 37 38) 1) (t 0)))

(defun info-process-handle-p (h)
  "T when H names the process: its pseudo-handle or a handle that GetInfo 0xF0000001 gave"
  (declare (type (unsigned-byte 32) h))
  (or (= h +pseudo-process+) (/= (handle-object h handle-process) handle-none)))

(defun info-local-region ()
  "GetInfo 20: the process's local region, mapped at the first ask"
  (when (= *info-local-made* 0)
    (vm-change +local-region+ #x1000 7 ms-tls perm-rw ma-all 0)
    (setq *info-local-made* 1))
  +local-region+)

(defun info-live-threads ()
  (thread-live-count))

(defun info-process-total ()
  "the process's total memory, never below what it already holds ([SCARLETNX] svc_mem.c, process_memory_total)"
  (let ((total (vm-total)) (used (vm-used)))
    (declare (type (unsigned-byte 64) total used))
    (if (> total used) total used)))

(defun info-of-process (id)
  "the answer to the process's GetInfo ID, one INFO-KNOWN-P answers"
  (declare (type (unsigned-byte 32) id))
  (let ((total (info-process-total)) (used (vm-used)))
    (declare (type (unsigned-byte 64) total used))
    (case id
      (2 (aspace-alias-base))
      (3 (aspace-alias-size))
      (4 (aspace-heap-base))
      (5 (aspace-heap-size))
      (6 total)
      (7 used)
      (12 (aspace-aslr-base))
      (13 (aspace-aslr-size))
      (14 (aspace-stack-base))
      (15 (aspace-stack-size))
      (16 *npdm-sysres*)
      (18 *npdm-title*)
      (21 (- total (min total *npdm-sysres*)))
      (22 (- used (min used *npdm-sysres*)))
      (23 1)
      (0 *npdm-core-mask*)
      (1 *npdm-prio-mask*)
      (17 (let ((sys (ash (- used (min used *npdm-sysres*)) -9)))
            (declare (type (unsigned-byte 64) sys))
            (min (logand (+ sys #xFFFF) (lognot #xFFFF)) *npdm-sysres*)))
      (20 (info-local-region))
      (24 (let ((live (info-live-threads))) (if (< live +thread-limit+) (- +thread-limit+ live) 0)))
      (33 #x1000)
      (36 (aspace-aslr-size))
      (t 0))))

;;; RandomEntropy (11): four words of the system's entropy, the subtype
;;; their index (0 to 3, else InvalidCombination), for no handle (0, else
;;; InvalidHandle), as [SCARLETNX] svc_mem.c (svc_get_info, entropy) answers
;;; it. There is no console's generator here: the words are a SplitMix64
;;; sequence [SPLITMIX], each with its low bit set as ScarletNX's, its seed
;;; the virtual clock at the first call, so that a run on the deterministic
;;; scheduler gets the same words each time. Said once.

(defconstant +info-entropy+ 11)
(declaim (type (simple-array (unsigned-byte 64) (4)) *info-entropy*)
         (type (unsigned-byte 8) *info-entropy-made*))
(defparameter *info-entropy* (make-array 4 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *info-entropy-made* 0)

(defun info-reset ()
  (setq *info-entropy-made* 0 *info-local-made* 0 *info-said* 0 *process-activity* 0 *reslimit-next* 1)
  (dotimes (i 40) (setf (aref *reslimit-limits* i) 0))
  (svc-extra-reset)
  (svc-debug-reset)
  nil)

(defun info-entropy (i)
  "the entropy's word I, 0 to 3"
  (declare (type (unsigned-byte 64) i))
  (when (= *info-entropy-made* 0)
    (let ((s (clock-now)))
      (declare (type (unsigned-byte 64) s))
      (say 0 "nx: GetInfo 11 answers a SplitMix64 sequence seeded with the virtual clock, " (udec s)
           " us (no console's generator to read)")
      (dotimes (k 4)
        (setq s (wrap 64 (+ s #x9E3779B97F4A7C15)))
        (let* ((z s)
               (z (wrap 64 (* (logxor z (ash z -30)) #xBF58476D1CE4E5B9)))
               (z (wrap 64 (* (logxor z (ash z -27)) #x94D049BB133111EB))))
          (declare (type (unsigned-byte 64) z))
          (setf (aref *info-entropy* k) (logior (logxor z (ash z -31)) 1)))))
    (setq *info-entropy-made* 1))
  (aref *info-entropy* i))

;; a core's subtype: 0 to 3, or -1 for all of them
(defun info-core-ok (sub)
  (declare (type (unsigned-byte 64) sub))
  (or (= sub #xFFFFFFFFFFFFFFFF) (< sub +cores+)))

;; svcGetInfo
(defsvc get-info
  (cond ((= (info-known-p info-type) 1)
         (cond ((/= info-subtype 0) rc-invalid-enum-value)
               ((not (info-process-handle-p handle)) rc-invalid-handle)
               (t (setq out (info-of-process info-type)) rc-ok)))
        ((= info-type +info-entropy+)
         (cond ((/= handle 0) rc-invalid-handle)
               ((>= info-subtype 4) rc-invalid-combination)
               (t (setq out (info-entropy info-subtype)) rc-ok)))
        ((= info-type 8) (setq out 0) rc-ok)
        ((= info-type 9)
         (cond ((/= handle 0) rc-invalid-handle)
               ((/= info-subtype 0) rc-invalid-combination)
               (t (let ((h (handle-new-kind handle-reslimit 0)))
                    (declare (type (unsigned-byte 32) h))
                    (if (= h 0) rc-out-of-handles (progn (setq out h) rc-ok))))))
        ((= info-type 10)
         (cond ((not (info-core-ok info-subtype)) rc-invalid-combination)
               ((/= handle 0) rc-invalid-handle)
               (t (setq out 0) rc-ok)))
        ((= info-type 19)
         (cond ((/= handle 0) rc-invalid-handle)
               ((> info-subtype 1) rc-invalid-combination)
               (t (setq out (if (= info-subtype 1) #x50 1)) rc-ok)))
        ((or (= info-type 25) (= info-type #xF0000002))
         (cond ((not (info-core-ok info-subtype)) rc-invalid-combination)
               ((= (thread-handle handle) thread-max) rc-invalid-handle)
               (t (setq out (a64-counter cpu)) rc-ok)))
        ((= info-type 26)
         (cond ((/= handle 0) rc-invalid-handle)
               ((/= info-subtype #x36) rc-invalid-combination)
               (t (setq out 1) rc-ok)))
        ((or (= info-type #xF0000001) (= info-type #xFDE9))
         (cond ((/= handle 0) rc-invalid-handle)
               ((/= info-subtype 0) rc-invalid-combination)
               (t (let ((h (handle-new-kind handle-process 0)))
                    (declare (type (unsigned-byte 32) h))
                    (if (= h 0) rc-out-of-handles (progn (setq out h) rc-ok))))))
        (t (when (< *info-said* 16)
             (setq *info-said* (+ *info-said* 1))
             (say 0 "nx: GetInfo " (hex info-type 8) " (subtype " (hex info-subtype 16) "): unknown, InvalidEnumValue"))
           rc-invalid-enum-value)))

;; svcGetProcessId (ScarletNX's get_process_id): the process's id, 0x51, for a handle to the process (the
;; pseudo-handle 0xFFFF8001, or a handle that GetInfo 0xF0000001 gave) or to one of its threads (the
;; pseudo-handle 0xFFFF8000 too); another handle is InvalidHandle
(defsvc get-process-id
  (if (or (info-process-handle-p process-handle) (/= (thread-handle process-handle) thread-max))
      (progn (setq out-process-id #x51) rc-ok)
      rc-invalid-handle))

;;; The resource limit's values (GetResourceLimitLimitValue 0x30, GetResourceLimitCurrentValue 0x31,
;;; GetResourceLimitPeakValue 0x37), as [SCARLETNX] svc.c (resource_limit) answers them: a resource past 4
;;; (Session) is InvalidEnumValue, then a handle that GetInfo 9 did not give is InvalidHandle. The
;;; limits: the total memory (GetInfo 6), 96 threads, 800 events, 256 transfer memories, 64 sessions. The current
;;; and the peak values are the same: the memory the process uses (GetInfo 7), the live threads, and 0 for the
;;; counts that are not kept.

(defun reslimit-check (h which)
  (declare (type (unsigned-byte 32) h which))
  (cond ((> which 4) rc-invalid-enum-value)
        ((= (handle-object h handle-reslimit) handle-none) rc-invalid-handle)
        (t rc-ok)))

(defun reslimit-value (idx which limit)
  "the value of resource WHICH (0 to 4) for resource limit slot IDX: its limit when LIMIT is 1, else its use"
  (declare (type (unsigned-byte 32) idx which limit))
  (if (= limit 1)
      (if (and (> idx 0) (< idx +reslimit-custom-max+))
          (aref *reslimit-limits* (+ (* idx 5) which))
          (case which (0 (info-process-total)) (1 +thread-limit+) (2 800) (3 256) (t 64)))
      (case which (0 (vm-used)) (1 (info-live-threads)) (t 0))))

;; svcGetResourceLimitLimitValue
(defsvc get-resource-limit-limit-value
  (let ((r (reslimit-check resource-limit-handle which)))
    (declare (type (unsigned-byte 32) r))
    (when (= r rc-ok)
      (let ((idx (handle-object resource-limit-handle handle-reslimit)))
        (declare (type (unsigned-byte 32) idx))
        (setq out-limit-value (sext 64 (reslimit-value idx which 1)))))
    r))

;; svcGetResourceLimitCurrentValue
(defsvc get-resource-limit-current-value
  (let ((r (reslimit-check resource-limit-handle which)))
    (declare (type (unsigned-byte 32) r))
    (when (= r rc-ok)
      (let ((idx (handle-object resource-limit-handle handle-reslimit)))
        (declare (type (unsigned-byte 32) idx))
        (setq out-current-value (sext 64 (reslimit-value idx which 0)))))
    r))

;; svcGetResourceLimitPeakValue
(defsvc get-resource-limit-peak-value
  (let ((r (reslimit-check resource-limit-handle which)))
    (declare (type (unsigned-byte 32) r))
    (when (= r rc-ok)
      (let ((idx (handle-object resource-limit-handle handle-reslimit)))
        (declare (type (unsigned-byte 32) idx))
        (setq out-peak-value (sext 64 (reslimit-value idx which 0)))))
    r))

;; svcCreateResourceLimit (0x7D)
(defsvc create-resource-limit
  (let* ((idx *reslimit-next*)
         (h (handle-new-kind handle-reslimit idx)))
    (declare (type (unsigned-byte 32) idx h))
    (if (= h 0)
        rc-out-of-handles
        (progn
          (setf (aref *reslimit-limits* (* idx 5)) (info-process-total)
                (aref *reslimit-limits* (+ (* idx 5) 1)) +thread-limit+
                (aref *reslimit-limits* (+ (* idx 5) 2)) 800
                (aref *reslimit-limits* (+ (* idx 5) 3)) 256
                (aref *reslimit-limits* (+ (* idx 5) 4)) 64)
          (setq *reslimit-next* (if (>= (+ idx 1) +reslimit-custom-max+) 1 (+ idx 1)))
          (setq out-handle h)
          rc-ok))))

;; svcSetResourceLimitLimitValue (0x7E)
(defsvc set-resource-limit-limit-value
  (let ((r (reslimit-check resource-limit-handle which)))
    (declare (type (unsigned-byte 32) r))
    (cond ((/= r rc-ok) r)
          ((< limit-value 0) rc-out-of-range)
          (t (let ((idx (handle-object resource-limit-handle handle-reslimit)))
               (declare (type (unsigned-byte 32) idx))
               (if (and (> idx 0) (< idx +reslimit-custom-max+))
                   (progn (setf (aref *reslimit-limits* (+ (* idx 5) which)) (wrap 64 limit-value)) rc-ok)
                   rc-invalid-state))))))

;; svcResetSignal (0x17): readable event, or process handle (InvalidState when not signaled, [SCARLETNX] svc.c)
(defsvc reset-signal
  (let ((e (handle-object handle handle-event)))
    (cond ((/= e handle-none)
           (if (not (event-signaled-p e)) rc-invalid-state (progn (event-clear e) rc-ok)))
          ((info-process-handle-p handle) rc-invalid-state)
          (t rc-invalid-handle))))

;; svcGetSystemInfo (0x6F)
(defsvc get-system-info
  (cond ((/= handle 0) rc-invalid-handle)
        ((= info-type 0)
         (if (> info-subtype 3)
             rc-invalid-combination
             (progn (setq out (case info-subtype (0 (vm-total)) (1 #x10000000) (2 #x18000000) (t #x8000000)))
                    rc-ok)))
        ((= info-type 1)
         (if (> info-subtype 3)
             rc-invalid-combination
             (progn (setq out (if (= info-subtype 0) (vm-used) 0)) rc-ok)))
        ((= info-type 2)
         (if (> info-subtype 1)
             rc-invalid-combination
             (progn (setq out (if (= info-subtype 1) #x50 1)) rc-ok)))
        (t rc-invalid-enum-value)))

;; svcGetProcessInfo (0x7C)
(defsvc get-process-info
  (cond ((not (info-process-handle-p process-handle)) rc-invalid-handle)
        ((= info-type 0) (setq out-info 2) rc-ok)
        (t rc-invalid-enum-value)))

;; svcSetProcessActivity (0x4F)
(defsvc set-process-activity
  (cond ((> process-activity 1) rc-invalid-enum-value)
        ((not (info-process-handle-p process-handle)) rc-invalid-handle)
        (t (setq *process-activity* (wrap 8 process-activity)) rc-ok)))

;; svcTerminateProcess (0x7B)
(defsvc terminate-process
  (if (not (info-process-handle-p process-handle)) rc-invalid-handle rc-ok))

;; svcGetThreadList (0x66, UNVERIFIED): validates count/buffer, no debug handle active -> InvalidHandle
(defsvc get-thread-list
  (cond ((or (< max-out-count 0) (> max-out-count #x10000)) rc-out-of-range)
        ((and (> max-out-count 0)
              (<= (wrap 64 (+ out-thread-ids (* 8 max-out-count))) out-thread-ids))
         rc-invalid-pointer)
        ((and (> max-out-count 0) (not (vm-writable out-thread-ids (* 8 max-out-count)))) rc-invalid-pointer)
        (t rc-invalid-handle)))

;; svcSetHardwareBreakPoint (0x6C, UNVERIFIED): validate breakpoint register index (0..15/16..31)
(defsvc set-hardware-break-point
  (if (< name 32) rc-ok rc-invalid-enum-value))
