;;;; hle.lisp - Horizon's kernel objects and the process's handle table.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The 3DS's kernel, high-level: one process (the application), its
;;;; threads, its synchronization objects, its memory blocks and its sessions
;;;; with the services, which are HLE too (../ipc, ../service). After
;;;; ScarletNX's src/3ds/kernel/kernel.c and thread.c ([SCARLETNX]), which
;;;; follow Azahar's kernel (unverified against the console).
;;;;
;;;; An object is a slot of the tables below: its kind, its references (the
;;;; handles to it, and the kernel's own), and four words whose meaning is
;;;; the kind's:
;;;;
;;;;   thread     A the thread's index
;;;;   mutex      A the owner's index + 1 (0: free), B the lock count
;;;;   semaphore  A the count, B the maximum
;;;;   event      A signaled, B the reset type (0 one-shot, 1 sticky, 2 pulse)
;;;;   timer      A signaled, B the reset type; *OBJ-AT* the next expiry, *OBJ-EVERY* the interval
;;;;   block      A its virtual address (0: not mapped), B its size, C its
;;;;              physical address (0: the application's own memory), D the
;;;;              other processes' permissions
;;;;   session    A the interface (ipc/iface.lisp), B the session's own (a
;;;;              file's index, a GSP thread), C a service's state
;;;;   arbiter, process, resource limit: none
;;;;
;;;; A handle is (generation << 9) | slot of the handle table [SCARLETNX
;;;; kernel.c]: 0 is no handle, #xFFFF8001 the process itself and #xFFFF8000
;;;; the current thread.

(defpackage :sys.ctr.hle
  (:use :cl :core :lib :lib.mii :isa.a32 :sys.ctr))

(in-package :sys.ctr.hle)

;;; ---- results -------------------------------------------------------------------------------------

(defconstant +ok+ 0)
(defconstant +r-invalid-handle+ #xD8E007F7)
(defconstant +r-timed-out+ #x09401BFE)
(defconstant +r-out-of-handles+ #xD8600413)
(defconstant +r-invalid-address+ #xE0E01BF5)
(defconstant +r-misaligned-address+ #xE0E01BF1)
(defconstant +r-misaligned-size+ #xE0E01BF2)
(defconstant +r-invalid-combination+ #xE0E01BEE)
(defconstant +r-invalid-state+ #xE0A01BF5)
(defconstant +r-out-of-range+ #xD8E007FD)
(defconstant +r-not-authorized+ #xD9001BEA)
(defconstant +r-out-of-memory+ #xC8601BF3)
(defconstant +r-not-found+ #xD88007FA)
(defconstant +r-not-implemented+ #xF8C007F4)
(defconstant +r-invalid-enum+ #xD8E007ED)    ; a value the call has no meaning for [AZAHAR] (errors.h)
(defconstant +r-too-many+ #xD8600413)
(defconstant +r-sync-cancelled+ #xC920181A)  ; ERR_SYNCHRONIZATION_CANCELED [AZAHAR]

;;; ---- objects -------------------------------------------------------------------------------------

(defconstant +o-free+ 0)
(defconstant +o-process+ 1)
(defconstant +o-thread+ 2)
(defconstant +o-mutex+ 3)
(defconstant +o-semaphore+ 4)
(defconstant +o-event+ 5)
(defconstant +o-timer+ 6)
(defconstant +o-block+ 7)
(defconstant +o-arbiter+ 8)
(defconstant +o-session+ 9)
(defconstant +o-limit+ 10)

(defconstant +objects+ 512)
(defconstant +handles+ 512)

(declaim (type (simple-array u8 (512)) *obj-kind*)
         (type (simple-array u32 (512)) *obj-refs* *obj-a* *obj-b* *obj-c* *obj-d*)
         (type (simple-array u64 (512)) *obj-at* *obj-every*)
         (type (simple-array u16 (512)) *h-obj* *h-gen*)
         (type u32 *process-obj* *limit-obj* *objects-live* *proc-ideal-cpu* *kernel-cpu-speed*)
         (type u8 *proc-affinity*))
(defparameter *obj-kind* (make-array 512 :element-type 'u8 :initial-element 0))
(defparameter *obj-refs* (make-array 512 :element-type 'u32 :initial-element 0))
(defparameter *obj-a* (make-array 512 :element-type 'u32 :initial-element 0))
(defparameter *obj-b* (make-array 512 :element-type 'u32 :initial-element 0))
(defparameter *obj-c* (make-array 512 :element-type 'u32 :initial-element 0))
(defparameter *obj-d* (make-array 512 :element-type 'u32 :initial-element 0))
(defparameter *obj-at* (make-array 512 :element-type 'u64 :initial-element 0))
(defparameter *obj-every* (make-array 512 :element-type 'u64 :initial-element 0))
;; a handle slot: 1 + its object (0: free), its generation
(defparameter *h-obj* (make-array 512 :element-type 'u16 :initial-element 0))
(defparameter *h-gen* (make-array 512 :element-type 'u16 :initial-element 0))
(defparameter *process-obj* 0)
(defparameter *limit-obj* 0)
(defparameter *objects-live* 0)
(defparameter *proc-affinity* 1)
(defparameter *proc-ideal-cpu* 0)
(defparameter *kernel-cpu-speed* 0)

(defmacro okind (o) `(aref *obj-kind* ,o))
(defmacro oa (o) `(aref *obj-a* ,o))
(defmacro ob (o) `(aref *obj-b* ,o))
(defmacro oc (o) `(aref *obj-c* ,o))
(defmacro od (o) `(aref *obj-d* ,o))

(defun obj-new (kind)
  "a new object of KIND, with no reference -> its slot, 0 when the table is full (slot 0 is never given)"
  (declare (type u32 kind))
  (let ((r 0) (i 1))
    (declare (type u32 r i))
    (loop while (and (= r 0) (< i +objects+))
          do (when (= (okind i) +o-free+) (setq r i))
             (setq i (+ i 1)))
    (unless (= r 0)
      (setf (okind r) kind (aref *obj-refs* r) 0 (oa r) 0 (ob r) 0 (oc r) 0 (od r) 0
            (aref *obj-at* r) 0 (aref *obj-every* r) 0)
      (setq *objects-live* (+ *objects-live* 1)))
    r))

(defun obj-ref (o) (declare (type u32 o)) (setf (aref *obj-refs* o) (+ (aref *obj-refs* o) 1)) nil)

(defun obj-unref (o)
  (declare (type u32 o))
  (when (> (aref *obj-refs* o) 0)
    (setf (aref *obj-refs* o) (- (aref *obj-refs* o) 1))
    (when (= (aref *obj-refs* o) 0)
      (obj-gone o)                    ; ipc.lisp
      ;; a thread's object stays while the thread runs: the thread table holds it
      (unless (= (okind o) +o-thread+)
        (setf (okind o) +o-free+)
        (setq *objects-live* (- *objects-live* 1)))))
  nil)

;;; ---- handles -------------------------------------------------------------------------------------

(defconstant +h-process+ #xFFFF8001)
(defconstant +h-thread+ #xFFFF8000)

(defun handle-new (o)
  "a handle to object O (a reference) -> the handle, 0 when the table is full"
  (declare (type u32 o))
  (let ((r 0) (i 1))
    (declare (type u32 r i))
    (loop while (and (= r 0) (< i +handles+))
          do (when (= (aref *h-obj* i) 0) (setq r i))
             (setq i (+ i 1)))
    (if (= r 0)
        0
        (let ((g (+ (logand (aref *h-gen* r) #x3FFF) 1)))
          (setf (aref *h-obj* r) (+ o 1) (aref *h-gen* r) g)
          (obj-ref o)
          (logior (ash g 9) r)))))

(defun handle-obj (h)
  "the object handle H names -> its slot, 0 for none"
  (declare (type u32 h))
  (cond ((= h +h-process+) *process-obj*)
        ((= h +h-thread+) (current-thread-obj))     ; thread.lisp
        ((or (= h 0) (>= (ash h -9) #x4000)) 0)
        (t (let ((i (logand h #x1FF)))
             (if (and (/= (aref *h-obj* i) 0) (= (aref *h-gen* i) (ash h -9))) (- (aref *h-obj* i) 1) 0)))))

(defun handle-of-kind (h kind)
  "the object handle H names when it is of KIND, else 0"
  (declare (type u32 h kind))
  (let ((o (handle-obj h)))
    (if (and (/= o 0) (= (okind o) kind)) o 0)))

(defun handle-close (h)
  "-> a result"
  (declare (type u32 h))
  (cond ((or (= h +h-process+) (= h +h-thread+)) +ok+)
        ((= (handle-obj h) 0) +r-invalid-handle+)
        (t (let* ((i (logand h #x1FF)) (o (- (aref *h-obj* i) 1)))
             (setf (aref *h-obj* i) 0)
             (obj-unref o)
             +ok+))))

(defun obj-handle (o)
  "a new handle to object O, which the caller made with no reference of its own -> the handle, 0 when
   the table is full (the object is let go then)"
  (declare (type u32 o))
  (let ((h (handle-new o)))
    (when (and (= h 0) (= (aref *obj-refs* o) 0))
      (setf (okind o) +o-free+)
      (setq *objects-live* (- *objects-live* 1)))
    h))

(defun handles-reset ()
  (dotimes (i +objects+) (setf (okind i) +o-free+ (aref *obj-refs* i) 0))
  (dotimes (i +handles+) (setf (aref *h-obj* i) 0 (aref *h-gen* i) 0))
  (setq *objects-live* 0 *proc-affinity* 1 *proc-ideal-cpu* 0 *kernel-cpu-speed* 0
        *process-obj* (obj-new +o-process+) *limit-obj* (obj-new +o-limit+))
  (obj-ref *process-obj*)
  (obj-ref *limit-obj*)
  nil)

;;; ---- once ----------------------------------------------------------------------------------------

;; what the kit says once: a key (a number of the caller's choosing) in a small table
(declaim (type (simple-array u32 (256)) *said*) (type u32 *said-count*))
(defparameter *said* (make-array 256 :element-type 'u32 :initial-element 0))
(defparameter *said-count* 0)

(defun first-time-p (key)
  "T the first time KEY is asked about (and at --log 3, every time)"
  (declare (type u32 key))
  (let ((seen nil))
    (dotimes (i *said-count*) (when (= (aref *said* i) key) (setq seen t)))
    (unless (or seen (>= *said-count* 256))
      (setf (aref *said* *said-count*) key)
      (setq *said-count* (+ *said-count* 1)))
    (or (not seen) (>= *fmt-verbose* 3))))
