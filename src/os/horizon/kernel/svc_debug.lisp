;;;; svc_debug.lisp - Horizon debug session and child-process SVCs (UNVERIFIED).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;;
;;;; Implements the remaining 15 SVCs of src/os/horizon/gen/svc.lisp:
;;;;   0x2E GetDebugFutureThreadInfo, 0x2F GetLastThreadInfo,
;;;;   0x60 DebugActiveProcess, 0x61 BreakDebugProcess, 0x62 TerminateDebugProcess,
;;;;   0x63 GetDebugEvent, 0x64 ContinueDebugEvent,
;;;;   0x67 GetDebugThreadContext, 0x68 SetDebugThreadContext,
;;;;   0x69 QueryDebugProcessMemory, 0x6A ReadDebugProcessMemory, 0x6B WriteDebugProcessMemory,
;;;;   0x6D GetDebugThreadParam, 0x79 CreateProcess, 0x7A StartProcess.
;;;; Marked UNVERIFIED until exercised against a live multi-process/debugger guest run.

(in-package :os.horizon.kernel)

(defconstant +dbg-max+ 8)
(defconstant +cproc-max+ 8)
(defconstant +dbg-event-size+ #x40)

(declaim (type (simple-array (unsigned-byte 8) (8)) *dbg-used* *dbg-broken* *dbg-terminated* *dbg-ev-pending*
                                                   *cproc-used* *cproc-started*)
         (type (simple-array (unsigned-byte 64) (8)) *dbg-pid* *cproc-pid* *cproc-stack*)
         (type (simple-array (signed-byte 32) (8)) *cproc-prio* *cproc-core*))

(defparameter *dbg-used*       (make-array 8 :element-type '(unsigned-byte 8)  :initial-element 0))
(defparameter *dbg-pid*        (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *dbg-broken*     (make-array 8 :element-type '(unsigned-byte 8)  :initial-element 0))
(defparameter *dbg-terminated* (make-array 8 :element-type '(unsigned-byte 8)  :initial-element 0))
(defparameter *dbg-ev-pending* (make-array 8 :element-type '(unsigned-byte 8)  :initial-element 0))

(defparameter *cproc-used*     (make-array 8 :element-type '(unsigned-byte 8)  :initial-element 0))
(defparameter *cproc-started*  (make-array 8 :element-type '(unsigned-byte 8)  :initial-element 0))
(defparameter *cproc-pid*      (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *cproc-prio*     (make-array 8 :element-type '(signed-byte 32)   :initial-element 0))
(defparameter *cproc-core*     (make-array 8 :element-type '(signed-byte 32)   :initial-element 0))
(defparameter *cproc-stack*    (make-array 8 :element-type '(unsigned-byte 64) :initial-element 0))

(defun svc-debug-reset ()
  "clear debug session and child-process tables at boot (called from info-reset)"
  (dotimes (i +dbg-max+)
    (setf (aref *dbg-used* i) 0 (aref *dbg-pid* i) 0 (aref *dbg-broken* i) 0
          (aref *dbg-terminated* i) 0 (aref *dbg-ev-pending* i) 0))
  (dotimes (i +cproc-max+)
    (setf (aref *cproc-used* i) 0 (aref *cproc-started* i) 0 (aref *cproc-pid* i) 0
          (aref *cproc-prio* i) 0 (aref *cproc-core* i) 0 (aref *cproc-stack* i) 0))
  nil)

(defun debug-unref (slot)
  (declare (type (unsigned-byte 32) slot))
  (when (< slot +dbg-max+)
    (setf (aref *dbg-used* slot) 0 (aref *dbg-pid* slot) 0 (aref *dbg-broken* slot) 0
          (aref *dbg-terminated* slot) 0 (aref *dbg-ev-pending* slot) 0))
  nil)

(defun cproc-unref (slot)
  (declare (type (unsigned-byte 32) slot))
  (when (< slot +cproc-max+)
    (setf (aref *cproc-used* slot) 0 (aref *cproc-started* slot) 0 (aref *cproc-pid* slot) 0
          (aref *cproc-prio* slot) 0 (aref *cproc-core* slot) 0 (aref *cproc-stack* slot) 0))
  nil)

(defun dbg-find-thread (tid)
  "thread slot matching 64-bit thread id TID (active or zombie), or THREAD-MAX"
  (declare (type (unsigned-byte 64) tid))
  (dotimes (i thread-max thread-max)
    (when (and (/= (aref *thr-state* i) thread-free) (= (aref *k-id* i) tid))
      (return i))))

(defun dbg-pid-known-p (pid)
  "T when PID is the active process (#x51) or a created child process"
  (declare (type (unsigned-byte 64) pid))
  (if (= pid #x51)
      t
      (dotimes (i +cproc-max+ nil)
        (when (and (= (aref *cproc-used* i) 1) (= (aref *cproc-pid* i) pid))
          (return t)))))

;;; ---- Direct 256-bit LastThreadContext SVCs (0x2E, 0x2F) -------------------------------------------

(eval-when (:compile-toplevel :load-toplevel :execute)
  (setq *kernel-svcs*
        (cons (cons #x2E 'svc-get-debug-future-thread-info)
              (cons (cons #x2F 'svc-get-last-thread-info)
                    (remove-if (lambda (e) (or (= (car e) #x2E) (= (car e) #x2F))) *kernel-svcs*)))))

;; svcGetDebugFutureThreadInfo (0x2E)
(defun svc-get-debug-future-thread-info (cpu)
  "svcGetDebugFutureThreadInfo (#x2E): return current thread LastThreadContext and TID if debug handle is valid"
  (declare (type a64 cpu))
  (let* ((dh (wrap 32 (aref (a64-x cpu) 2)))
         (slot (handle-object dh handle-debug))
         (tcpu (aref *k-cpu* *thr-current*)))
    (declare (type (unsigned-byte 32) dh slot) (type a64 tcpu))
    (if (= slot handle-none)
        (setf (aref (a64-x cpu) 0) rc-invalid-handle
              (aref (a64-x cpu) 1) 0 (aref (a64-x cpu) 2) 0 (aref (a64-x cpu) 3) 0
              (aref (a64-x cpu) 4) 0 (aref (a64-x cpu) 5) 0 (aref (a64-x cpu) 6) 0
              (aref (a64-x cpu) 7) 0)
        (setf (aref (a64-x cpu) 0) rc-ok
              (aref (a64-x cpu) 1) (aref (a64-x tcpu) 29)
              (aref (a64-x cpu) 2) (aref (a64-x tcpu) 31)
              (aref (a64-x cpu) 3) (aref (a64-x tcpu) 30)
              (aref (a64-x cpu) 4) (a64-pc tcpu)
              (aref (a64-x cpu) 5) (aref *k-id* *thr-current*)
              (aref (a64-x cpu) 6) 0 (aref (a64-x cpu) 7) 0)))
  nil)

;; svcGetLastThreadInfo (0x2F)
(defun svc-get-last-thread-info (cpu)
  "svcGetLastThreadInfo (#x2F): return current thread fp/sp/lr/pc, TLS address, and flags 0"
  (declare (type a64 cpu))
  (let ((tcpu (aref *k-cpu* *thr-current*)))
    (declare (type a64 tcpu))
    (setf (aref (a64-x cpu) 0) rc-ok
          (aref (a64-x cpu) 1) (aref (a64-x tcpu) 29)
          (aref (a64-x cpu) 2) (aref (a64-x tcpu) 31)
          (aref (a64-x cpu) 3) (aref (a64-x tcpu) 30)
          (aref (a64-x cpu) 4) (a64-pc tcpu)
          (aref (a64-x cpu) 5) (aref *k-tls* *thr-current*)
          (aref (a64-x cpu) 6) 0 (aref (a64-x cpu) 7) 0))
  nil)

;;; ---- Standard Debug SVCs (0x60..0x64, 0x67..0x6B, 0x6D) ------------------------------------------

;; svcDebugActiveProcess (0x60)
(defsvc debug-active-process
  (if (not (dbg-pid-known-p process-id))
      rc-not-found
      (let ((slot (dotimes (i +dbg-max+ +dbg-max+)
                    (when (= (aref *dbg-used* i) 0) (return i)))))
        (declare (type (unsigned-byte 32) slot))
        (if (= slot +dbg-max+)
            rc-out-of-resource
            (let ((h (handle-new-kind handle-debug slot)))
              (declare (type (unsigned-byte 32) h))
              (if (= h 0)
                  rc-out-of-handles
                  (progn
                    (setf (aref *dbg-used* slot) 1
                          (aref *dbg-pid* slot) process-id
                          (aref *dbg-broken* slot) 0
                          (aref *dbg-terminated* slot) 0
                          (aref *dbg-ev-pending* slot) 1)
                    (setq out-handle h)
                    rc-ok)))))))

;; svcBreakDebugProcess (0x61)
(defsvc break-debug-process
  (let ((slot (handle-object debug-handle handle-debug)))
    (declare (type (unsigned-byte 32) slot))
    (if (= slot handle-none)
        rc-invalid-handle
        (progn
          (setf (aref *dbg-broken* slot) 1
                (aref *dbg-ev-pending* slot) (logior (aref *dbg-ev-pending* slot) 4))
          rc-ok))))

;; svcTerminateDebugProcess (0x62)
(defsvc terminate-debug-process
  (let ((slot (handle-object debug-handle handle-debug)))
    (declare (type (unsigned-byte 32) slot))
    (if (= slot handle-none)
        rc-invalid-handle
        (progn
          (setf (aref *dbg-terminated* slot) 1)
          rc-ok))))

;; svcGetDebugEvent (0x63)
(defsvc get-debug-event
  (let ((slot (handle-object debug-handle handle-debug)))
    (declare (type (unsigned-byte 32) slot))
    (cond ((= slot handle-none) rc-invalid-handle)
          ((not (vm-writable out-info +dbg-event-size+)) rc-invalid-pointer)
          ((= (aref *dbg-ev-pending* slot) 0) rc-not-found)
          (t
           (let ((pend (aref *dbg-ev-pending* slot))
                 (ev-type 0))
             (declare (type (unsigned-byte 8) pend) (type (unsigned-byte 32) ev-type))
             (dotimes (i +dbg-event-size+) (ww8 (+ out-info i) 0))
             (cond ((/= (logand pend 1) 0)
                    (setq ev-type 0)
                    (setf (aref *dbg-ev-pending* slot) (logand pend (lognot 1)))
                    (ww64 (+ out-info #x10) (aref *dbg-pid* slot)))
                   ((/= (logand pend 2) 0)
                    (setq ev-type 1)
                    (setf (aref *dbg-ev-pending* slot) (logand pend (lognot 2))))
                   (t
                    (setq ev-type 4) ; Exception (debugger break)
                    (setf (aref *dbg-ev-pending* slot) (logand pend (lognot 4)))))
             (ww32 out-info ev-type)
             (ww32 (+ out-info 4) 0)
             (ww64 (+ out-info 8) (aref *k-id* *thr-current*))
             rc-ok)))))

;; svcContinueDebugEvent (0x64)
(defsvc continue-debug-event
  (let ((slot (handle-object debug-handle handle-debug)))
    (declare (type (unsigned-byte 32) slot) (ignorable flags thread-ids))
    (cond ((= slot handle-none) rc-invalid-handle)
          ((or (< num-thread-ids 0) (> num-thread-ids #x10000)) rc-out-of-range)
          ((and (> num-thread-ids 0) (/= (vm-readable-len thread-ids (* 8 num-thread-ids)) (* 8 num-thread-ids))) rc-invalid-pointer)
          (t
           (setf (aref *dbg-broken* slot) 0)
           rc-ok))))

;; svcGetDebugThreadContext (0x67)
(defsvc get-debug-thread-context
  (let ((slot (handle-object debug-handle handle-debug))
        (tslot (dbg-find-thread thread-id)))
    (declare (type (unsigned-byte 32) slot tslot))
    (cond ((= slot handle-none) rc-invalid-handle)
          ((not (vm-writable out-context +context-size+)) rc-invalid-pointer)
          ((= tslot thread-max) rc-not-found)
          (t
           (let ((tcpu (aref *k-cpu* tslot)))
             (declare (type a64 tcpu))
             (dotimes (i (ash +context-size+ -3)) (ww64 (+ out-context (* 8 i)) 0))
             (when (/= (logand context-flags 2) 0)
               (dotimes (i 29) (ww64 (+ out-context (* 8 i)) (aref (a64-x tcpu) i))))
             (when (/= (logand context-flags 1) 0)
               (ww64 (+ out-context (* 8 29)) (aref (a64-x tcpu) 29))
               (ww64 (+ out-context (* 8 30)) (aref (a64-x tcpu) 30))
               (ww64 (+ out-context (* 8 31)) (aref (a64-x tcpu) 31))
               (ww64 (+ out-context #x100) (a64-pc tcpu))
               (ww32 (+ out-context #x108) (ash (a64-nzcv tcpu) 28)))
             (when (/= (logand context-flags 4) 0)
               (dotimes (i 32)
                 (let ((v (aref (a64-v tcpu) i)))
                   (ww64 (+ out-context #x110 (* 16 i)) (ldb (byte 64 0) v))
                   (ww64 (+ out-context #x118 (* 16 i)) (ldb (byte 64 64) v))))
               (ww32 (+ out-context #x310) (a64-fpcr tcpu))
               (ww32 (+ out-context #x314) (a64-fpsr tcpu)))
             (when (/= (logand context-flags 8) 0)
               (ww64 (+ out-context #x318) (a64-tpidr tcpu)))
             rc-ok)))))

;; svcSetDebugThreadContext (0x68)
(defsvc set-debug-thread-context
  (let ((slot (handle-object debug-handle handle-debug))
        (tslot (dbg-find-thread thread-id)))
    (declare (type (unsigned-byte 32) slot tslot))
    (cond ((= slot handle-none) rc-invalid-handle)
          ((/= (vm-readable-len context +context-size+) +context-size+) rc-invalid-pointer)
          ((= tslot thread-max) rc-not-found)
          (t
           (let ((tcpu (aref *k-cpu* tslot)))
             (declare (type a64 tcpu))
             (when (/= (logand context-flags 2) 0)
               (dotimes (i 29) (setf (aref (a64-x tcpu) i) (wr64 (+ context (* 8 i))))))
             (when (/= (logand context-flags 1) 0)
               (setf (aref (a64-x tcpu) 29) (wr64 (+ context (* 8 29)))
                     (aref (a64-x tcpu) 30) (wr64 (+ context (* 8 30)))
                     (aref (a64-x tcpu) 31) (wr64 (+ context (* 8 31)))
                     (a64-pc tcpu) (wr64 (+ context #x100))
                     (a64-nzcv tcpu) (bit-field (wr32 (+ context #x108)) 28 4)))
             (when (/= (logand context-flags 4) 0)
               (dotimes (i 32)
                 (setf (aref (a64-v tcpu) i)
                       (logior (wr64 (+ context #x110 (* 16 i)))
                               (ash (wr64 (+ context #x118 (* 16 i))) 64))))
               (setf (a64-fpcr tcpu) (wr32 (+ context #x310))
                     (a64-fpsr tcpu) (wr32 (+ context #x314))))
             (when (/= (logand context-flags 8) 0)
               (setf (a64-tpidr tcpu) (wr64 (+ context #x318))))
             rc-ok)))))

;; svcQueryDebugProcessMemory (0x69)
(defsvc query-debug-process-memory
  (let ((slot (handle-object process-handle handle-debug)))
    (declare (type (unsigned-byte 32) slot))
    (cond ((= slot handle-none) rc-invalid-handle)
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
             rc-ok)))))

;; svcReadDebugProcessMemory (0x6A)
(defsvc read-debug-process-memory
  (let ((slot (handle-object debug-handle handle-debug)))
    (declare (type (unsigned-byte 32) slot))
    (cond ((= slot handle-none) rc-invalid-handle)
          ((= size 0) rc-ok)
          ((<= (wrap 64 (+ address size)) address) rc-invalid-current-memory)
          ((<= (wrap 64 (+ buffer size)) buffer) rc-invalid-pointer)
          ((/= (vm-readable-len address size) size) rc-invalid-current-memory)
          ((not (vm-writable buffer size)) rc-invalid-pointer)
          (t
           (dotimes (i size)
             (ww8 (+ buffer i) (wr8 (+ address i))))
           rc-ok))))

;; svcWriteDebugProcessMemory (0x6B)
(defsvc write-debug-process-memory
  (let ((slot (handle-object debug-handle handle-debug)))
    (declare (type (unsigned-byte 32) slot))
    (cond ((= slot handle-none) rc-invalid-handle)
          ((= size 0) rc-ok)
          ((<= (wrap 64 (+ address size)) address) rc-invalid-current-memory)
          ((<= (wrap 64 (+ buffer size)) buffer) rc-invalid-pointer)
          ((/= (vm-readable-len buffer size) size) rc-invalid-pointer)
          ((not (vm-writable address size)) rc-invalid-current-memory)
          (t
           (dotimes (i size)
             (ww8 (+ address i) (wr8 (+ buffer i))))
           rc-ok))))

;; svcGetDebugThreadParam (0x6D)
(defsvc get-debug-thread-param
  (let ((slot (handle-object debug-handle handle-debug))
        (tslot (dbg-find-thread thread-id)))
    (declare (type (unsigned-byte 32) slot tslot))
    (cond ((= slot handle-none) rc-invalid-handle)
          ((= tslot thread-max) rc-not-found)
          ((= param 0) (setq out-32 (wrap 32 (aref *k-base-prio* tslot)) out-64 0) rc-ok)
          ((= param 1) (setq out-32 (aref *thr-state* tslot) out-64 0) rc-ok)
          ((= param 2) (setq out-32 (wrap 32 (aref *k-ideal* tslot)) out-64 0) rc-ok)
          ((= param 3) (setq out-32 (wrap 32 (aref *thr-core* tslot)) out-64 0) rc-ok)
          ((= param 4) (setq out-32 0 out-64 (ash 1 (aref *thr-core* tslot))) rc-ok)
          (t rc-invalid-enum-value))))

;;; ---- Process Creation SVCs (0x79, 0x7A) ----------------------------------------------------------

;; svcCreateProcess (0x79)
(defsvc create-process
  (cond ((or (< num-caps 0) (> num-caps #x10000)) rc-out-of-range)
        ((/= (vm-readable-len parameters #x40) #x40) rc-invalid-pointer)
        ((and (> num-caps 0) (/= (vm-readable-len caps (* 4 num-caps)) (* 4 num-caps))) rc-invalid-pointer)
        (t
         (let ((slot (dotimes (i +cproc-max+ +cproc-max+)
                       (when (= (aref *cproc-used* i) 0) (return i)))))
           (declare (type (unsigned-byte 32) slot))
           (if (= slot +cproc-max+)
               rc-out-of-resource
               (let ((h (handle-new-kind handle-child-proc slot)))
                 (declare (type (unsigned-byte 32) h))
                 (if (= h 0)
                     rc-out-of-handles
                     (progn
                       (setf (aref *cproc-used* slot) 1
                             (aref *cproc-started* slot) 0
                             (aref *cproc-pid* slot) (+ #x52 slot))
                       (setq out-handle h)
                       rc-ok))))))))

;; svcStartProcess (0x7A)
(defsvc start-process
  (let ((slot (handle-object process-handle handle-child-proc)))
    (declare (type (unsigned-byte 32) slot))
    (cond ((= slot handle-none) rc-invalid-handle)
          ((or (< priority 0) (> priority 63)) rc-invalid-priority)
          ((or (< core-id 0) (>= core-id +cores+)) rc-invalid-core-id)
          ((/= (logand main-thread-stack-size +page-mask+) 0) rc-invalid-size)
          ((/= (aref *cproc-started* slot) 0) rc-invalid-state)
          (t
           (setf (aref *cproc-started* slot) 1
                 (aref *cproc-prio* slot) priority
                 (aref *cproc-core* slot) core-id
                 (aref *cproc-stack* slot) main-thread-stack-size)
           rc-ok))))
