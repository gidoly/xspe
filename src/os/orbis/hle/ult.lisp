;;;; ult.lisp - libSceUlt: user-level threads, their mutexes, condition variables, semaphores, rwlocks, queues.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The library's objects are blocks of the program's memory (256 bytes, 512 for a queue, its data pool and
;;;; an ulthread, 4096 for a runtime), cleared when made; what they hold is kept here, in a table of
;;;; +ult-max+ objects found by their address (kind, eight fields, a name of 31 characters). An ulthread is a
;;;; thread of thread.lisp's scheduler running entry(arg), its result the status a join gets, as [KYTYPS5]
;;;; and [ANYPS5] make it (a pthread each; the context the program gives is not its stack). The waits block
;;;; through the scheduler (thread-block on +wait-ult+ and the object, the call made again when woken); a
;;;; call that blocked keeps phase 1 (2: a condition wait taking its mutex again) so that it counts its
;;;; waiter once. A queue's data are the slots of its data pool: in the pool's work area (the data, then a
;;;; link of 4 bytes a slot), as the size sceUltQueueDataResourcePoolGetWorkAreaSize gives allows; a pool
;;;; with none gets a block of the kernel's heap.
;;;;
;;;; Facts: [ANYPS5] core/libs/prx/libSceUlt/Export.cpp, src/ReaderWriterLock.cpp and SceUltTypes.hpp (the
;;;; error codes, the checks of each call and of the "_" versions, the work-area sizes, the option blocks'
;;;; header "ubilamtl" "cig" and the runtime's defaults, the info layouts), and [KYTYPS5]
;;;; src/libs/libUlt.cpp (the 23 calls it has). The two disagree on the work-area sizes, the mutex option
;;;; block (KytyPS5: 16 bytes, its attribute at 8; AnyPS5: 128 bytes, at 16) and a semaphore's negative
;;;; initial count (KytyPS5: ULT_ERROR_RANGE; AnyPS5 keeps it): AnyPS5's library is the more complete
;;;; (every call, the info calls, the "_" checks), and its answers are taken but for the negative count,
;;;; which KytyPS5's answer refuses. Every option-block initializer writes the header and the build
;;;; version (AnyPS5 writes it for a mutex's and a runtime's only, zeroes the others, and then refuses a
;;;; zeroed block in the "_" creates: *(unverified)* that the console writes the header for each). The
;;;; owner or waiter that is an ulthread is named by the ulthread's address, of type 2 (AnyPS5: the first
;;;; bytes of its name), a pthread by its handle, of type 1; a waiting ulthread is listed in no info, as
;;;; AnyPS5 lists none.

(in-package :os.orbis)

(defconstant +ult-null+ #x80810001)
(defconstant +ult-alignment+ #x80810002)
(defconstant +ult-range+ #x80810003)
(defconstant +ult-invalid+ #x80810004)
(defconstant +ult-permission+ #x80810005)
(defconstant +ult-state+ #x80810006)
(defconstant +ult-busy+ #x80810007)
(defconstant +ult-again+ #x80810008)
(defconstant +wait-ult+ 41)            ; a wait on an Ult object (its address; +1: a queue's pushers, a writer)
(defconstant +ult-none+ #xFFFFFFFF)    ; no slot of a data pool

;; the kinds of object
(defconstant +ult-wpool+ 1)            ; waiting queue resource pool: threads 0, sync objects 1, work area 2
(defconstant +ult-dpool+ 2)            ; queue data pool: data 0, size 1, queues 2, wpool 3, base 4, free 5, used 6
(defconstant +ult-queue+ 3)            ; queue: size 0, wpool 1, dpool 2, head 3, tail 4, items 5, pushers 6, poppers 7
(defconstant +ult-mutex+ 4)            ; attribute 0, wpool 1, owner 2, count 3, waiters 4, conditions 5, cond waiters 6
(defconstant +ult-cond+ 5)             ; mutex 0, waiters 1
(defconstant +ult-sema+ 6)             ; resources 0, wpool 1, waiters 2
(defconstant +ult-rwlock+ 7)           ; readers 0, writer 1, waiters 2, wpool 3
(defconstant +ult-runtime+ 8)          ; ulthreads 0, workers 1, work area 2
(defconstant +ult-thread+ 9)           ; thread 0, runtime 1, joining 2

(defconstant +ult-max+ 1024)
(declaim (type (simple-array u64 (1024)) *ult-addr* *ult-kind*) (type (simple-array u64 (8192)) *ult-f*)
         (type (simple-array u8 (32768)) *ult-name*) (type u32 *ult-n*))
(defparameter *ult-addr* (make-array 1024 :element-type 'u64 :initial-element 0))
(defparameter *ult-kind* (make-array 1024 :element-type 'u64 :initial-element 0))
(defparameter *ult-f* (make-array 8192 :element-type 'u64 :initial-element 0))
(defparameter *ult-name* (make-array 32768 :element-type 'u8 :initial-element 0))
(defparameter *ult-n* 0)              ; the slots used so far (the high-water mark)

(defmacro uf (s k) `(aref *ult-f* (+ (* ,s 8) ,k)))

(defun ult-find (addr kind)
  "the slot of the object of KIND at ADDR, or +ult-max+"
  (declare (type u64 addr kind))
  (let ((r +ult-max+))
    (declare (type u32 r))
    (when (/= addr 0)
      (dotimes (i *ult-n*)
        (when (and (= r +ult-max+) (= (aref *ult-addr* i) addr) (= (aref *ult-kind* i) kind)) (setq r i))))
    r))

(defun ult-new (addr kind name clear)
  "a new object of KIND at ADDR named by the string at NAME (0: none), its CLEAR bytes zeroed -> its slot, or
   +ult-max+ when the table is full"
  (declare (type u64 addr kind name clear))
  (let ((r +ult-max+))
    (declare (type u32 r))
    (dotimes (i *ult-n*) (when (and (= r +ult-max+) (= (aref *ult-kind* i) 0)) (setq r i)))
    (when (and (= r +ult-max+) (< *ult-n* +ult-max+)) (setq r *ult-n* *ult-n* (wrap 32 (+ *ult-n* 1))))
    (if (= r +ult-max+)
        (say 1 "ult: more than " (udec +ult-max+) " objects, refused")
        (let ((n (if (= name 0) 0 (cstr-len (wrap 32 name) 31))))
          (setf (aref *ult-addr* r) addr (aref *ult-kind* r) kind)
          (dotimes (k 8) (setf (uf r k) 0))
          (dotimes (k 32) (setf (aref *ult-name* (+ (* r 32) k)) (if (< k n) (mem-read 8 (+ name k)) 0)))
          (guest-zero (wrap 32 addr) clear)))
    r))

(defun ult-free (s) (declare (type u32 s)) (setf (aref *ult-kind* s) 0 (aref *ult-addr* s) 0) 0)

(defun ult-pool-bad (p)
  "1 when P names no waiting queue resource pool (0 names none, and is good)"
  (declare (type u64 p))
  (b2i (and (/= p 0) (= (ult-find p +ult-wpool+) +ult-max+))))

(defun ult-self-of (th)
  "the slot of the ulthread that thread TH is, or +ult-max+"
  (declare (type u64 th))
  (let ((r +ult-max+))
    (declare (type u32 r))
    (dotimes (i *ult-n*) (when (and (= r +ult-max+) (= (aref *ult-kind* i) +ult-thread+) (= (uf i 0) th)) (setq r i)))
    r))
(defun ult-self () "the slot of the ulthread the current thread is, or +ult-max+" (ult-self-of *cur-thread*))

(defun ult-missing (addr)
  "the error of a call on an object not found: ULT_ERROR_NULL for 0, else ULT_ERROR_STATE"
  (declare (type u64 addr))
  (if (= addr 0) +ult-null+ +ult-state+))

(defun ult-block-phase (s field obj phase)
  "the current thread waits on OBJ, counted in field FIELD of slot S -> 0 (the call is made again when
   woken, in PHASE); ULT_ERROR_AGAIN when it cannot block (in a guest-call). PHASE is set before the
   switch: after it, SET-THREAD-PHASE would write the next runnable thread's phase."
  (declare (type u32 s) (type u64 field obj phase))
  (setf (uf s field) (+ (uf s field) 1))
  (set-thread-phase phase)
  (if (= (thread-block +wait-ult+ obj 0) 1)
      0
      (progn (setf (uf s field) (- (uf s field) 1)) (set-thread-phase 0)
             (say 1 "ult: a wait in a guest-call, refused") +ult-again+)))

(defun ult-block (s field obj)
  "the current thread waits on OBJ, counted in field FIELD of slot S -> 0 (the call is made again when
   woken, in phase 1); ULT_ERROR_AGAIN when it cannot block (in a guest-call)"
  (declare (type u32 s) (type u64 field obj))
  (ult-block-phase s field obj 1))

(defun ult-unwait (s field ph)
  "a call made again after its wait (PH not 0) counts its waiter off field FIELD of slot S"
  (declare (type u32 s) (type u64 field ph))
  (when (and (/= ph 0) (> (uf s field) 0)) (setf (uf s field) (- (uf s field) 1)))
  nil)

(defun ult-neg-or-0 (n) (declare (type u64 n)) (or (= (wrap 32 n) 0) (logbitp 31 n)))

;;; ---- option blocks ----------------------------------------------------------------------------------
;;; 128 bytes, 8-aligned: the header #x6C696275 #x6C746D61 #x67696300, the build version at 12, the rest 0
;;; (a mutex's attribute at 16, 1 recursive); a runtime's has its defaults after the version

(defun ult-opt-init (p build)
  (declare (type u64 p build))
  (cond ((= p 0) +ult-null+)
        ((/= (logand p 7) 0) +ult-alignment+)
        (t (guest-zero (wrap 32 p) 128)
           (mem-write 32 p #x6C696275 :le) (mem-write 32 (+ p 4) #x6C746D61 :le)
           (mem-write 32 (+ p 8) #x67696300 :le) (mem-write 32 (+ p 12) build :le)
           0)))

(defun ult-opt-check (p)
  "an option block given to a \"_\" create: none, or the header and zeros after the version"
  (declare (type u64 p))
  (cond ((= p 0) 0)
        ((/= (logand p 7) 0) +ult-alignment+)
        ((or (/= (mem-read 32 p :le) #x6C696275) (/= (mem-read 32 (+ p 4) :le) #x6C746D61)
             (/= (mem-read 32 (+ p 8) :le) #x67696300))
         +ult-invalid+)
        (t (let ((bad 0))
             (dotimes (k 112) (when (/= (mem-read 8 (+ p 16 k)) 0) (setq bad 1)))
             (if (= bad 1) +ult-invalid+ 0)))))

(defhle "libSceUlt" "sceUltMutexOptParamInitialize" :ret :i32 :args ((p :addr) (build :u32)) (ult-opt-init p build))
(defhle "libSceUlt" "_sceUltMutexOptParamInitialize" :ret :i32 :args ((p :addr) (build :u32)) (ult-opt-init p build))
(defhle "libSceUlt" "sceUltSemaphoreOptParamInitialize" :ret :i32 :args ((p :addr) (build :u32)) (ult-opt-init p build))
(defhle "libSceUlt" "_sceUltSemaphoreOptParamInitialize" :ret :i32 :args ((p :addr) (build :u32)) (ult-opt-init p build))
(defhle "libSceUlt" "sceUltQueueOptParamInitialize" :ret :i32 :args ((p :addr) (build :u32)) (ult-opt-init p build))
(defhle "libSceUlt" "_sceUltQueueOptParamInitialize" :ret :i32 :args ((p :addr) (build :u32)) (ult-opt-init p build))
(defhle "libSceUlt" "sceUltQueueDataResourcePoolOptParamInitialize" :ret :i32 :args ((p :addr) (build :u32)) (ult-opt-init p build))
(defhle "libSceUlt" "_sceUltQueueDataResourcePoolOptParamInitialize" :ret :i32 :args ((p :addr) (build :u32)) (ult-opt-init p build))
(defhle "libSceUlt" "sceUltWaitingQueueResourcePoolOptParamInitialize" :ret :i32 :args ((p :addr) (build :u32)) (ult-opt-init p build))
(defhle "libSceUlt" "_sceUltWaitingQueueResourcePoolOptParamInitialize" :ret :i32 :args ((p :addr) (build :u32)) (ult-opt-init p build))
(defhle "libSceUlt" "sceUltUlthreadOptParamInitialize" :ret :i32 :args ((p :addr) (build :u32)) (ult-opt-init p build))
(defhle "libSceUlt" "_sceUltUlthreadOptParamInitialize" :ret :i32 :args ((p :addr) (build :u32)) (ult-opt-init p build))
(defhle "libSceUlt" "sceUltConditionVariableOptParamInitialize" :ret :i32 :args ((p :addr) (build :u32)) (ult-opt-init p build))
(defhle "libSceUlt" "_sceUltConditionVariableOptParamInitialize" :ret :i32 :args ((p :addr) (build :u32)) (ult-opt-init p build))
(defhle "libSceUlt" "sceUltReaderWriterLockOptParamInitialize" :ret :i32 :args ((p :addr) (build :u32)) (ult-opt-init p build))
(defhle "libSceUlt" "_sceUltReaderWriterLockOptParamInitialize" :ret :i32 :args ((p :addr) (build :u32)) (ult-opt-init p build))

;; the runtime's: after the version, the words #x4000 0 #x1FFF 0 #x2BC 4 ([ANYPS5])
(defun ult-runtime-opt-init (p build)
  (declare (type u64 p build))
  (if (= p 0)
      +ult-null+
      (progn (guest-zero (wrap 32 p) 128)
             (mem-write 32 p #x6C696275 :le) (mem-write 32 (+ p 4) #x6C746D61 :le)
             (mem-write 32 (+ p 8) #x67696300 :le) (mem-write 32 (+ p 12) build :le)
             (mem-write 32 (+ p 16) #x4000 :le) (mem-write 32 (+ p 24) #x1FFF :le)
             (mem-write 32 (+ p 32) #x2BC :le) (mem-write 32 (+ p 36) 4 :le)
             0)))
(defhle "libSceUlt" "sceUltUlthreadRuntimeOptParamInitialize" :ret :i32 :args ((p :addr) (build :u32)) (ult-runtime-opt-init p build))
(defhle "libSceUlt" "_sceUltUlthreadRuntimeOptParamInitialize" :ret :i32 :args ((p :addr) (build :u32)) (ult-runtime-opt-init p build))

;;; ---- the library ------------------------------------------------------------------------------------

(defhle "libSceUlt" "sceUltInitialize" :ret :i32 :args () 0)

;; every object goes, its waiters woken (they find it gone: ULT_ERROR_STATE); not while an ulthread is
(defhle "libSceUlt" "sceUltFinalize" :ret :i32 :args ()
  (let ((busy 0))
    (dotimes (i *ult-n*) (when (= (aref *ult-kind* i) +ult-thread+) (setq busy 1)))
    (if (= busy 1)
        +ult-busy+
        (progn
          (dotimes (i *ult-n*)
            (when (/= (aref *ult-kind* i) 0)
              (thread-wake +wait-ult+ (aref *ult-addr* i))
              (thread-wake +wait-ult+ (+ (aref *ult-addr* i) 1))
              (ult-free i)))
          (setq *ult-n* 0)
          0))))

;;; ---- waiting queue resource pools -------------------------------------------------------------------

(defhle "libSceUlt" "sceUltWaitingQueueResourcePoolGetWorkAreaSize" :ret :u64 :args ((threads :u32) (syncs :u32))
  (* 32 (+ (wrap 32 syncs) (* 2 (wrap 32 threads)) 2)))

(defun ult-wpool-create (p name threads syncs wa)
  (declare (type u64 p name threads syncs wa))
  (cond ((= p 0) +ult-null+)
        ((/= (ult-find p +ult-wpool+) +ult-max+) +ult-state+)
        (t (let ((s (ult-new p +ult-wpool+ name 256)))
             (if (= s +ult-max+)
                 +ult-again+
                 (progn (setf (uf s 0) (wrap 32 threads) (uf s 1) (wrap 32 syncs) (uf s 2) wa) 0))))))
(defhle "libSceUlt" "sceUltWaitingQueueResourcePoolCreate" :ret :i32 :args ((p :addr) (name :addr) (threads :u32) (syncs :u32) (wa :addr) (opt :addr) (buildversion :u32))
  (ult-wpool-create p name threads syncs wa))
(defhle "libSceUlt" "_sceUltWaitingQueueResourcePoolCreate" :ret :i32 :args ((p :addr) (name :addr) (threads :u32) (syncs :u32) (wa :addr) (opt :addr))
  (cond ((= p 0) +ult-null+)
        ((/= (logand p 7) 0) +ult-alignment+)
        ((= name 0) +ult-null+)
        ((/= (ult-opt-check opt) 0) (ult-opt-check opt))
        ((or (= (wrap 32 threads) 0) (= (wrap 32 syncs) 0)) +ult-invalid+)
        ((/= (logand wa 7) 0) +ult-alignment+)
        ((= wa 0) +ult-null+)
        (t (ult-wpool-create p name threads syncs wa))))

;; refused while an object of the pool has a waiter (a rwlock's: ULT_ERROR_BUSY)
(defhle "libSceUlt" "sceUltWaitingQueueResourcePoolDestroy" :ret :i32 :args ((p :addr))
  (let ((s (ult-find p +ult-wpool+)) (r 0))
    (declare (type u64 r))
    (if (= s +ult-max+)
        (ult-missing p)
        (progn
          (dotimes (i *ult-n*)
            (let ((k (aref *ult-kind* i)))
              (cond ((and (= k +ult-mutex+) (= (uf i 1) p) (/= (uf i 4) 0)) (setq r +ult-state+))
                    ((and (= k +ult-sema+) (= (uf i 1) p) (/= (uf i 2) 0)) (setq r +ult-state+))
                    ((and (= k +ult-queue+) (= (uf i 1) p) (or (/= (uf i 6) 0) (/= (uf i 7) 0))) (setq r +ult-state+))
                    ((and (= k +ult-rwlock+) (= (uf i 3) p) (/= (uf i 2) 0) (= r 0)) (setq r +ult-busy+)))))
          (when (= r 0) (ult-free s))
          r))))

;;; ---- queue data resource pools ----------------------------------------------------------------------

(defhle "libSceUlt" "sceUltQueueDataResourcePoolGetWorkAreaSize" :ret :u64 :args ((ndata :u32) (size :u64) (nqueue :u32))
  (+ (* (wrap 32 ndata) size) (* 32 (+ (wrap 32 nqueue) (* 2 (wrap 32 ndata)) 3))))

(defun ult-link-ea (ps i)
  "the address of the link of slot I of the data pool of slot PS"
  (declare (type u32 ps) (type u64 i))
  (+ (uf ps 4) (* (uf ps 0) (uf ps 1)) (* 4 i)))

(defun ult-dpool-create (p name ndata size nqueue wpool wa)
  (declare (type u64 p name ndata size nqueue wpool wa))
  (let ((nd (wrap 32 ndata)) (nq (wrap 32 nqueue)))
    (cond ((= p 0) +ult-null+)
          ((/= (logand p 7) 0) +ult-alignment+)
          ((or (= nd 0) (= nq 0) (= size 0)) +ult-range+)
          ((= (ult-pool-bad wpool) 1) +ult-invalid+)
          ((/= (ult-find p +ult-dpool+) +ult-max+) +ult-state+)
          (t (let ((base (if (/= wa 0) wa (heap-alloc (+ (* nd size) (* 4 nd)) 16))))
               (if (= base 0)
                   (progn (say 1 "ult: no memory for a queue data pool") +ult-again+)
                   (let ((s (ult-new p +ult-dpool+ name 512)))
                     (if (= s +ult-max+)
                         +ult-again+
                         (progn
                           (setf (uf s 0) nd (uf s 1) size (uf s 2) nq (uf s 3) wpool (uf s 4) base (uf s 5) 0 (uf s 6) 0)
                           ;; the free list: each slot links to the next, the last to none
                           (dotimes (i nd)
                             (mem-write 32 (ult-link-ea s i) (if (< (+ i 1) nd) (+ i 1) +ult-none+) :le))
                           0)))))))))
(defhle "libSceUlt" "sceUltQueueDataResourcePoolCreate" :ret :i32 :args ((p :addr) (name :addr) (ndata :u32) (size :u64) (nqueue :u32) (wpool :addr) (workarea :addr) (optparam :addr) (buildversion :u32))
  (ult-dpool-create p name ndata size nqueue wpool workarea))
(defhle "libSceUlt" "_sceUltQueueDataResourcePoolCreate" :ret :i32 :args ((p :addr) (name :addr) (ndata :u32) (size :u64) (nqueue :u32) (wpool :addr) (workarea :addr) (optparam :addr))
  (let ((wa workarea) (opt optparam))
    (cond ((= p 0) +ult-null+)
          ((/= (logand p 7) 0) +ult-alignment+)
          ((/= (ult-opt-check opt) 0) (ult-opt-check opt))
          ((or (= (wrap 32 ndata) 0) (= size 0) (= (wrap 32 nqueue) 0)) +ult-invalid+)
          ((/= (logand wa 7) 0) +ult-alignment+)
          ((or (= wa 0) (= name 0)) +ult-null+)
          ((/= (logand wpool 7) 0) +ult-alignment+)
          (t (ult-dpool-create p name ndata size nqueue wpool wa)))))
(defhle "libSceUlt" "sceUltQueueDataResourcePoolDestroy" :ret :i32 :args ((p :addr))
  (let ((s (ult-find p +ult-dpool+)))
    (cond ((= s +ult-max+) (ult-missing p))
          ((/= (uf s 6) 0) +ult-busy+)
          (t (ult-free s)))))

;;; ---- queues -------------------------------------------------------------------------------------------

(defun ult-queue-create (q name size wpool dpool)
  (declare (type u64 q name size wpool dpool))
  (let ((ps (ult-find dpool +ult-dpool+)))
    (cond ((= q 0) +ult-null+)
          ((/= (logand q 7) 0) +ult-alignment+)
          ((= size 0) +ult-range+)
          ((= ps +ult-max+) +ult-invalid+)
          ((= (ult-pool-bad wpool) 1) +ult-invalid+)
          ((/= (ult-find q +ult-queue+) +ult-max+) +ult-state+)
          ((or (> size (uf ps 1)) (/= wpool (uf ps 3))) +ult-invalid+)
          ((= (uf ps 6) (uf ps 2)) +ult-busy+)
          (t (let ((s (ult-new q +ult-queue+ name 512)))
               (if (= s +ult-max+)
                   +ult-again+
                   (progn (setf (uf s 0) size (uf s 1) wpool (uf s 2) dpool (uf s 3) +ult-none+ (uf s 4) +ult-none+)
                          (setf (uf ps 6) (+ (uf ps 6) 1))
                          0)))))))
(defhle "libSceUlt" "sceUltQueueCreate" :ret :i32 :args ((q :addr) (name :addr) (size :u64) (wpool :addr) (dpool :addr) (opt :addr) (buildversion :u32)) (ult-queue-create q name size wpool dpool))
(defhle "libSceUlt" "_sceUltQueueCreate" :ret :i32 :args ((q :addr) (name :addr) (size :u64) (wpool :addr) (dpool :addr) (opt :addr))
  (let ((ps (ult-find dpool +ult-dpool+)))
    (cond ((or (= q 0) (= name 0) (= dpool 0)) +ult-null+)
          ((/= (logand (logior q wpool dpool) 7) 0) +ult-alignment+)
          ((= ps +ult-max+) +ult-invalid+)
          ((or (= size 0) (> size (uf ps 1))) +ult-invalid+)
          ((/= (ult-opt-check opt) 0) (ult-opt-check opt))
          (t (ult-queue-create q name size wpool dpool)))))

(defun ult-wake-pushers (dpool)
  "space in the data pool DPOOL: its queues' pushers try again"
  (declare (type u64 dpool))
  (dotimes (i *ult-n*)
    (when (and (= (aref *ult-kind* i) +ult-queue+) (= (uf i 2) dpool))
      (thread-wake +wait-ult+ (+ (aref *ult-addr* i) 1))))
  nil)

(defun ult-push (q data try)
  "DATA (the queue's size of bytes) to the tail of the queue at Q; with no free slot, wait (pushers: Q + 1)
   or, TRY, ULT_ERROR_AGAIN"
  (declare (type u64 q data try))
  (let ((ph (thread-phase)) (s (ult-find q +ult-queue+)))
    (set-thread-phase 0)
    (if (= s +ult-max+)
        (ult-missing q)
        (let ((ps (ult-find (uf s 2) +ult-dpool+)))
          (ult-unwait s 6 ph)
          (cond ((= data 0) +ult-null+)
                ((= ps +ult-max+) +ult-state+)
                ((= (uf ps 5) +ult-none+) (if (= try 1) +ult-again+ (ult-block s 6 (+ q 1))))
                (t (let ((slot (uf ps 5)))
                     (guest-move (wrap 32 (+ (uf ps 4) (* slot (uf ps 1)))) (wrap 32 data) (uf s 0))
                     (setf (uf ps 5) (mem-read 32 (ult-link-ea ps slot) :le))
                     (mem-write 32 (ult-link-ea ps slot) +ult-none+ :le)
                     (if (= (uf s 4) +ult-none+)
                         (setf (uf s 3) slot)
                         (mem-write 32 (ult-link-ea ps (uf s 4)) slot :le))
                     (setf (uf s 4) slot (uf s 5) (+ (uf s 5) 1))
                     (thread-wake +wait-ult+ q)
                     0)))))))

(defun ult-pop (q data try)
  "the head of the queue at Q to DATA; with none, wait (poppers: Q) or, TRY, ULT_ERROR_AGAIN"
  (declare (type u64 q data try))
  (let ((ph (thread-phase)) (s (ult-find q +ult-queue+)))
    (set-thread-phase 0)
    (if (= s +ult-max+)
        (ult-missing q)
        (let ((ps (ult-find (uf s 2) +ult-dpool+)))
          (ult-unwait s 7 ph)
          (cond ((= data 0) +ult-null+)
                ((= ps +ult-max+) +ult-state+)
                ((= (uf s 3) +ult-none+) (if (= try 1) +ult-again+ (ult-block s 7 q)))
                (t (let ((slot (uf s 3)))
                     (guest-move (wrap 32 data) (wrap 32 (+ (uf ps 4) (* slot (uf ps 1)))) (uf s 0))
                     (setf (uf s 3) (mem-read 32 (ult-link-ea ps slot) :le))
                     (when (= (uf s 3) +ult-none+) (setf (uf s 4) +ult-none+))
                     (mem-write 32 (ult-link-ea ps slot) (uf ps 5) :le)
                     (setf (uf ps 5) slot (uf s 5) (- (uf s 5) 1))
                     (ult-wake-pushers (uf s 2))
                     0)))))))

(defhle "libSceUlt" "sceUltQueuePush" :ret :i32 :args ((q :addr) (data :addr)) (ult-push q data 0))
(defhle "libSceUlt" "sceUltQueueTryPush" :ret :i32 :args ((q :addr) (data :addr)) (ult-push q data 1))
(defhle "libSceUlt" "sceUltQueuePop" :ret :i32 :args ((q :addr) (data :addr)) (ult-pop q data 0))
(defhle "libSceUlt" "sceUltQueueTryPop" :ret :i32 :args ((q :addr) (data :addr)) (ult-pop q data 1))

;; its items go back to the pool's free slots
(defhle "libSceUlt" "sceUltQueueDestroy" :ret :i32 :args ((q :addr))
  (let ((s (ult-find q +ult-queue+)))
    (cond ((= s +ult-max+) (ult-missing q))
          ((or (/= (uf s 6) 0) (/= (uf s 7) 0)) +ult-state+)
          (t (let ((ps (ult-find (uf s 2) +ult-dpool+)))
               (when (/= ps +ult-max+)
                 (when (/= (uf s 4) +ult-none+)
                   (mem-write 32 (ult-link-ea ps (uf s 4)) (uf ps 5) :le)
                   (setf (uf ps 5) (uf s 3)))
                 (setf (uf ps 6) (- (uf ps 6) 1))
                 (ult-wake-pushers (uf s 2)))
               (ult-free s))))))

;;; ---- mutexes ------------------------------------------------------------------------------------------
;;; the owner is the thread + 1 (0: free); a recursive mutex (attribute bit 0) counts its locks, another
;;; locked again by its owner is ULT_ERROR_STATE

(defun ult-mutex-create (m name wpool opt)
  (declare (type u64 m name wpool opt))
  (cond ((= m 0) +ult-null+)
        ((= (ult-pool-bad wpool) 1) +ult-invalid+)
        ((/= (ult-find m +ult-mutex+) +ult-max+) +ult-state+)
        (t (let ((attr (if (= opt 0) 0 (mem-read 32 (+ opt 16) :le))) (s (ult-new m +ult-mutex+ name 256)))
             (if (= s +ult-max+) +ult-again+ (progn (setf (uf s 0) attr (uf s 1) wpool) 0))))))
(defhle "libSceUlt" "sceUltMutexCreate" :ret :i32 :args ((m :addr) (name :addr) (wpool :addr) (opt :addr) (buildversion :u32)) (ult-mutex-create m name wpool opt))
(defhle "libSceUlt" "_sceUltMutexCreate" :ret :i32 :args ((m :addr) (name :addr) (wpool :addr) (opt :addr))
  (cond ((or (= m 0) (= name 0) (= wpool 0)) +ult-null+)
        ((/= (logand (logior m opt wpool) 7) 0) +ult-alignment+)
        ((and (/= opt 0) (or (/= (ult-opt-check opt) 0) (> (mem-read 32 (+ opt 16) :le) 1))) +ult-invalid+)
        (t (ult-mutex-create m name wpool opt))))

(defhle "libSceUlt" "sceUltMutexDestroy" :ret :i32 :args ((m :addr))
  (let ((s (ult-find m +ult-mutex+)))
    (cond ((= s +ult-max+) (ult-missing m))
          ((or (/= (uf s 3) 0) (/= (uf s 4) 0) (/= (uf s 5) 0) (/= (uf s 6) 0)) +ult-state+)
          (t (ult-free s)))))

(defun ult-mutex-lock (m try)
  (declare (type u64 m try))
  (let ((ph (thread-phase)) (s (ult-find m +ult-mutex+)) (me (+ *cur-thread* 1)))
    (set-thread-phase 0)
    (if (= s +ult-max+)
        (ult-missing m)
        (progn
          (ult-unwait s 4 ph)
          (cond ((= (uf s 2) me)
                 (if (= (logand (uf s 0) 1) 0) +ult-state+ (progn (setf (uf s 3) (+ (uf s 3) 1)) 0)))
                ((= (uf s 3) 0) (setf (uf s 2) me (uf s 3) 1) 0)
                ((= try 1) +ult-busy+)
                (t (ult-block s 4 m)))))))
(defhle "libSceUlt" "sceUltMutexLock" :ret :i32 :args ((m :addr)) (ult-mutex-lock m 0))
(defhle "libSceUlt" "sceUltMutexTryLock" :ret :i32 :args ((m :addr)) (ult-mutex-lock m 1))
(defhle "libSceUlt" "sceUltMutexUnlock" :ret :i32 :args ((m :addr))
  (let ((s (ult-find m +ult-mutex+)))
    (cond ((= s +ult-max+) (ult-missing m))
          ((/= (uf s 2) (+ *cur-thread* 1)) +ult-permission+)
          (t (setf (uf s 3) (- (uf s 3) 1))
             (when (= (uf s 3) 0)
               (setf (uf s 2) 0)
               (thread-wake +wait-ult+ m))
             0))))

;;; ---- condition variables --------------------------------------------------------------------------
;;; on its mutex (an Ult mutex); a wait gives the mutex up (held once), waits for a signal (phase 1), then
;;; takes it again (phase 2 while another has it). A signal wakes the longest waiter, SignalAll each.

(defun ult-cond-create (c name m)
  (declare (type u64 c name m))
  (let ((ms (ult-find m +ult-mutex+)))
    (cond ((or (= c 0) (= m 0)) +ult-null+)
          ((= ms +ult-max+) +ult-invalid+)
          ((/= (ult-find c +ult-cond+) +ult-max+) +ult-state+)
          (t (let ((s (ult-new c +ult-cond+ name 0)))
               (if (= s +ult-max+)
                   +ult-again+
                   (progn (setf (uf s 0) m (uf ms 5) (+ (uf ms 5) 1)) 0)))))))
;; (cond name mutex opt build): an option block is not read (AnyPS5 has none)
(defhle "libSceUlt" "sceUltConditionVariableCreate" :ret :i32 :args ((c :addr) (name :addr) (m :addr) (opt :addr) (buildversion :u32)) (ult-cond-create c name m))
(defhle "libSceUlt" "_sceUltConditionVariableCreate" :ret :i32 :args ((c :addr) (name :addr) (m :addr) (opt :addr) (buildversion :u32)) (ult-cond-create c name m))
(defhle "libSceUlt" "sceUltConditionVariableDestroy" :ret :i32 :args ((c :addr))
  (let ((s (ult-find c +ult-cond+)))
    (cond ((= s +ult-max+) (ult-missing c))
          ((/= (uf s 1) 0) +ult-busy+)
          (t (let ((ms (ult-find (uf s 0) +ult-mutex+)))
               (when (and (/= ms +ult-max+) (> (uf ms 5) 0)) (setf (uf ms 5) (- (uf ms 5) 1)))
               (ult-free s))))))

(defun ult-cond-signal (c all)
  (declare (type u64 c all))
  (let ((s (ult-find c +ult-cond+)))
    (cond ((= s +ult-max+) (ult-missing c))
          ((= (ult-find (uf s 0) +ult-mutex+) +ult-max+) +ult-state+)
          (t (if (= all 1) (thread-wake +wait-ult+ c) (thread-wake-one +wait-ult+ c)) 0))))
(defhle "libSceUlt" "sceUltConditionVariableSignal" :ret :i32 :args ((c :addr))
  (cond ((= c 0) +ult-null+)
        ((/= (logand c 7) 0) +ult-alignment+)
        (t (ult-cond-signal c 0))))
(defhle "libSceUlt" "sceUltConditionVariableSignalAll" :ret :i32 :args ((c :addr)) (ult-cond-signal c 1))

(defun ult-cond-retake (ms m)
  "a woken condition wait takes its mutex (slot MS, at M) again, or waits for it in phase 2"
  (declare (type u32 ms) (type u64 m))
  (if (= (uf ms 3) 0)
      (progn (setf (uf ms 2) (+ *cur-thread* 1) (uf ms 3) 1)
             (when (> (uf ms 6) 0) (setf (uf ms 6) (- (uf ms 6) 1)))
             0)
      (ult-block-phase ms 4 m 2)))

(defhle "libSceUlt" "sceUltConditionVariableWait" :ret :i32 :args ((c :addr))
  (let* ((ph (thread-phase)) (s (ult-find c +ult-cond+))
         (m (if (= s +ult-max+) 0 (uf s 0))) (ms (ult-find m +ult-mutex+)))
    (set-thread-phase 0)
    (cond ((= s +ult-max+) (ult-missing c))
          ((= ms +ult-max+) +ult-state+)
          ((= ph 1) (ult-unwait s 1 ph) (ult-cond-retake ms m))
          ((= ph 2) (ult-unwait ms 4 ph) (ult-cond-retake ms m))
          ((or (/= (uf ms 2) (+ *cur-thread* 1)) (= (uf ms 3) 0)) +ult-state+)
          ((/= (uf ms 3) 1) (say 1 "ult: a condition wait with its mutex held more than once, refused") +ult-state+)
          (t (setf (uf ms 2) 0 (uf ms 3) 0 (uf ms 6) (+ (uf ms 6) 1))
             (thread-wake +wait-ult+ m)
             (let ((r (ult-block s 1 c)))
               (if (= r 0) 0 (progn (setf (uf ms 2) (+ *cur-thread* 1) (uf ms 3) 1 (uf ms 6) (- (uf ms 6) 1)) r)))))))

;;; ---- semaphores -----------------------------------------------------------------------------------

(defun ult-sema-create (sem name init wpool)
  (declare (type u64 sem name init wpool))
  (cond ((= sem 0) +ult-null+)
        ((/= (logand sem 7) 0) +ult-alignment+)
        ((logbitp 31 init) +ult-range+)
        ((= (ult-pool-bad wpool) 1) +ult-invalid+)
        ((/= (ult-find sem +ult-sema+) +ult-max+) +ult-state+)
        (t (let ((s (ult-new sem +ult-sema+ name 256)))
             (if (= s +ult-max+) +ult-again+ (progn (setf (uf s 0) (wrap 32 init) (uf s 1) wpool) 0))))))
(defhle "libSceUlt" "sceUltSemaphoreCreate" :ret :i32 :args ((sem :addr) (name :addr) (init :u32) (wpool :addr) (opt :addr) (buildversion :u32)) (ult-sema-create sem name init wpool))
(defhle "libSceUlt" "_sceUltSemaphoreCreate" :ret :i32 :args ((sem :addr) (name :addr) (init :u32) (wpool :addr) (opt :addr))
  (cond ((or (= sem 0) (= name 0)) +ult-null+)
        ((/= (logand (logior sem wpool) 7) 0) +ult-alignment+)
        ((/= (ult-opt-check opt) 0) (ult-opt-check opt))
        (t (ult-sema-create sem name init wpool))))

(defun ult-sema-find (sem n)
  "the slot of the semaphore at SEM for a request of N resources, or an error code (> +ult-max+)"
  (declare (type u64 sem n))
  (cond ((= sem 0) +ult-null+)
        ((/= (logand sem 7) 0) +ult-alignment+)
        ((ult-neg-or-0 n) +ult-range+)
        (t (let ((s (ult-find sem +ult-sema+))) (if (= s +ult-max+) +ult-state+ s)))))

(defun ult-sema-acquire (sem n try)
  (declare (type u64 sem n try))
  (let ((ph (thread-phase)) (s (ult-sema-find sem n)) (k (wrap 32 n)))
    (set-thread-phase 0)
    (if (>= s +ult-max+)
        s
        (progn
          (ult-unwait s 2 ph)
          (cond ((>= (uf s 0) k) (setf (uf s 0) (- (uf s 0) k)) 0)
                ((= try 1) +ult-again+)
                (t (ult-block s 2 sem)))))))
(defhle "libSceUlt" "sceUltSemaphoreAcquire" :ret :i32 :args ((sem :addr) (n :i32)) (ult-sema-acquire sem n 0))
(defhle "libSceUlt" "sceUltSemaphoreTryAcquire" :ret :i32 :args ((sem :addr) (n :i32)) (ult-sema-acquire sem n 1))
(defhle "libSceUlt" "sceUltSemaphoreRelease" :ret :i32 :args ((sem :addr) (n :i32))
  (let ((s (ult-sema-find sem n)) (k (wrap 32 n)))
    (cond ((>= s +ult-max+) s)
          ((> (uf s 0) (- #x7FFFFFFF k)) +ult-range+)
          (t (setf (uf s 0) (+ (uf s 0) k)) (thread-wake +wait-ult+ sem) 0))))
(defhle "libSceUlt" "sceUltSemaphoreDestroy" :ret :i32 :args ((sem :addr))
  (cond ((= sem 0) +ult-null+)
        ((/= (logand sem 7) 0) +ult-alignment+)
        (t (let ((s (ult-find sem +ult-sema+)))
             (cond ((= s +ult-max+) +ult-state+)
                   ((/= (uf s 2) 0) +ult-state+)
                   (t (ult-free s)))))))

;;; ---- reader-writer locks --------------------------------------------------------------------------
;;; readers wait on the lock's address, writers on it + 1; the writer is the thread + 1

(defun ult-rw-create (l name wpool)
  (declare (type u64 l name wpool))
  (cond ((= l 0) +ult-null+)
        ((= (ult-pool-bad wpool) 1) +ult-invalid+)
        ((/= (ult-find l +ult-rwlock+) +ult-max+) +ult-state+)
        (t (let ((s (ult-new l +ult-rwlock+ name 256)))
             (if (= s +ult-max+) +ult-again+ (progn (setf (uf s 3) wpool) 0))))))
(defhle "libSceUlt" "sceUltReaderWriterLockCreate" :ret :i32 :args ((l :addr) (name :addr) (wpool :addr) (opt :addr) (buildversion :u32)) (ult-rw-create l name wpool))
(defhle "libSceUlt" "_sceUltReaderWriterLockCreate" :ret :i32 :args ((l :addr) (name :addr) (wpool :addr) (opt :addr) (buildversion :u32)) (ult-rw-create l name wpool))
(defhle "libSceUlt" "sceUltReaderWriterLockDestroy" :ret :i32 :args ((l :addr))
  (let ((s (ult-find l +ult-rwlock+)))
    (cond ((= s +ult-max+) (ult-missing l))
          ((or (/= (uf s 0) 0) (/= (uf s 1) 0) (/= (uf s 2) 0)) +ult-busy+)
          (t (ult-free s)))))

(defun ult-rw-lock (l wr try)
  (declare (type u64 l wr try))
  (let ((ph (thread-phase)) (s (ult-find l +ult-rwlock+)) (me (+ *cur-thread* 1)))
    (set-thread-phase 0)
    (if (= s +ult-max+)
        (ult-missing l)
        (progn
          (ult-unwait s 2 ph)
          (cond ((= (uf s 1) me) +ult-state+)
                ((and (= wr 0) (= (uf s 1) 0)) (setf (uf s 0) (+ (uf s 0) 1)) 0)
                ((and (= wr 1) (= (uf s 1) 0) (= (uf s 0) 0)) (setf (uf s 1) me) 0)
                ((= try 1) +ult-busy+)
                (t (ult-block s 2 (+ l wr))))))))
(defhle "libSceUlt" "sceUltReaderWriterLockLockRead" :ret :i32 :args ((l :addr)) (ult-rw-lock l 0 0))
(defhle "libSceUlt" "sceUltReaderWriterLockTryLockRead" :ret :i32 :args ((l :addr)) (ult-rw-lock l 0 1))
(defhle "libSceUlt" "sceUltReaderWriterLockLockWrite" :ret :i32 :args ((l :addr)) (ult-rw-lock l 1 0))
(defhle "libSceUlt" "sceUltReaderWriterLockTryLockWrite" :ret :i32 :args ((l :addr)) (ult-rw-lock l 1 1))
(defhle "libSceUlt" "sceUltReaderWriterLockUnlockRead" :ret :i32 :args ((l :addr))
  (let ((s (ult-find l +ult-rwlock+)))
    (cond ((= s +ult-max+) (ult-missing l))
          ((= (uf s 0) 0) +ult-state+)
          (t (setf (uf s 0) (- (uf s 0) 1))
             (when (= (uf s 0) 0) (thread-wake +wait-ult+ l) (thread-wake +wait-ult+ (+ l 1)))
             0))))
(defhle "libSceUlt" "sceUltReaderWriterLockUnlockWrite" :ret :i32 :args ((l :addr))
  (let ((s (ult-find l +ult-rwlock+)))
    (cond ((= s +ult-max+) (ult-missing l))
          ((/= (uf s 1) (+ *cur-thread* 1)) +ult-state+)
          (t (setf (uf s 1) 0) (thread-wake +wait-ult+ l) (thread-wake +wait-ult+ (+ l 1)) 0))))

;;; ---- runtimes and ulthreads -----------------------------------------------------------------------

(defhle "libSceUlt" "sceUltUlthreadRuntimeGetWorkAreaSize" :ret :u64 :args ((maxu :u32) (workers :u32))
  (let* ((mx (wrap 32 maxu)) (w (wrap 32 workers)) (total (+ mx w))
         (nodes (* 32 (+ (* 2 mx) 4)))
         (area (logand (+ nodes (* 4 mx) 7) #x3FFFFFFFF8))
         (sched (+ (* 32 (+ (* 2 w) 4)) (* 32 (+ (* 2 total) 4)))))
    (+ area sched (* 512 w) (* 8 (+ mx total)))))

(defun ult-runtime-create (rt name maxu workers wa opt)
  (declare (type u64 rt name maxu workers wa opt))
  (cond ((= rt 0) +ult-null+)
        ((and (/= opt 0) (or (/= (mem-read 32 opt :le) #x6C696275) (/= (mem-read 32 (+ opt 4) :le) #x6C746D61)
                             (/= (mem-read 32 (+ opt 8) :le) #x67696300)))
         +ult-invalid+)
        ((/= (ult-find rt +ult-runtime+) +ult-max+) +ult-state+)
        (t (let ((s (ult-new rt +ult-runtime+ name 4096)))
             (if (= s +ult-max+)
                 +ult-again+
                 (progn (setf (uf s 0) (wrap 32 maxu) (uf s 1) (wrap 32 workers) (uf s 2) wa) 0))))))
(defhle "libSceUlt" "sceUltUlthreadRuntimeCreate" :ret :i32 :args ((rt :addr) (name :addr) (maxu :u32) (workers :u32) (wa :addr) (opt :addr) (buildversion :u32))
  (ult-runtime-create rt name maxu workers wa opt))
(defhle "libSceUlt" "_sceUltUlthreadRuntimeCreate" :ret :i32 :args ((rt :addr) (name :addr) (maxu :u32) (workers :u32) (wa :addr) (opt :addr))
  (ult-runtime-create rt name maxu workers wa opt))
(defhle "libSceUlt" "sceUltUlthreadRuntimeDestroy" :ret :i32 :args ((rt :addr))
  (let ((s (ult-find rt +ult-runtime+)) (busy 0))
    (dotimes (i *ult-n*) (when (and (= (aref *ult-kind* i) +ult-thread+) (= (uf i 1) rt)) (setq busy 1)))
    (cond ((= s +ult-max+) (ult-missing rt))
          ((= busy 1) +ult-state+)
          (t (ult-free s)))))

;; (ulthread name entry arg context sizeContext runtime opt build): a thread of the scheduler running
;; entry(arg); its handle is kept in the ulthread's first 8 bytes
(defun ult-thread-create (u name entry arg rt)
  (declare (type u64 u name entry arg rt))
  (cond ((or (= u 0) (= entry 0) (= rt 0)) +ult-null+)
        ((or (= (ult-find rt +ult-runtime+) +ult-max+) (/= (ult-find u +ult-thread+) +ult-max+)) +ult-state+)
        (t (let ((s (ult-new u +ult-thread+ name 512)))
             (cond ((= s +ult-max+) +ult-again+)
                   ((/= (thread-create u 0 entry arg name) 0) (ult-free s) (guest-zero (wrap 32 u) 8) +ult-again+)
                   (t (setf (uf s 0) (thread-of-handle (mem-read 64 u :le)) (uf s 1) rt (uf s 2) 0) 0))))))
(defhle "libSceUlt" "sceUltUlthreadCreate" :ret :i32 :args ((u :addr) (name :addr) (entry :addr) (arg :u64) (ctx :addr) (size :u64) (runtime :addr) (optparam :addr) (buildversion :u32)) (ult-thread-create u name entry arg runtime))
(defhle "libSceUlt" "_sceUltUlthreadCreate" :ret :i32 :args ((u :addr) (name :addr) (entry :addr) (arg :u64) (ctx :addr) (size :u64) (runtime :addr) (optparam :addr)) (ult-thread-create u name entry arg runtime))

;; a join waits for the thread's end (+wait-join+), then gives its 32-bit status and frees it
(defun ult-join (u status try)
  (declare (type u64 u status try))
  (let ((ph (thread-phase)) (s (ult-find u +ult-thread+)))
    (set-thread-phase 0)
    (if (= s +ult-max+)
        (ult-missing u)
        (let ((t1 (uf s 0)))
          (when (/= ph 0) (setf (uf s 2) 0))
          (cond ((= (aref *thr-state* t1) +thr-exited+)
                 (unless (= status 0) (mem-write 32 status (aref *thr-ret* t1) :le))
                 (setf (aref *thr-state* t1) +thr-free+)
                 (ult-free s))
                ((= try 1) +ult-again+)
                ((or (= (uf s 2) 1) (= t1 *cur-thread*)) +ult-state+)
                (t (setf (uf s 2) 1)
                   (set-thread-phase 1)
                   (if (= (thread-block +wait-join+ (thread-handle t1) 0) 1)
                       0
                       (progn (setf (uf s 2) 0) (set-thread-phase 0)
                              (say 1 "ult: a join in a guest-call, refused") +ult-state+))))))))
(defhle "libSceUlt" "sceUltUlthreadJoin" :ret :i32 :args ((u :addr) (status :addr)) (ult-join u status 0))
(defhle "libSceUlt" "sceUltUlthreadTryJoin" :ret :i32 :args ((u :addr) (status :addr)) (ult-join u status 1))
(defhle "libSceUlt" "sceUltUlthreadGetSelf" :ret :i32 :args ((out :addr))
  (let ((s (ult-self)))
    (cond ((= out 0) +ult-null+)
          ((= s +ult-max+) +ult-state+)
          (t (mem-write 64 out (aref *ult-addr* s) :le) 0))))
(defhle "libSceUlt" "sceUltUlthreadYield" :ret :i32 :args () (if (= (ult-self) +ult-max+) +ult-state+ (thread-yield 0)))
(defhle "libSceUlt" "sceUltUlthreadExit" :ret :i32 :args ((status :i32))
  (if (= (ult-self) +ult-max+) +ult-state+ (thread-exit (wrap 32 status))))

;;; ---- the info calls ---------------------------------------------------------------------------------
;;; (object *info *waitingThreads capacity): the info block (its size at 0, the object at 8, the name at
;;; 16), then up to CAPACITY records of 64 bytes (size 64, the thread, its type, the wait's value: a
;;; queue's popper 1, pusher 2; a rwlock's reader 1, writer 2), each record's size checked first

(defun ult-owner-write (ea owner)
  "the owner (thread + 1, 0 none) to the info's owner pointer at EA: an ulthread's address, or a thread's
   handle -> its type (2 an ulthread, 1 a thread, 0 none)"
  (declare (type u64 ea owner))
  (if (= owner 0)
      0
      (let ((s (ult-self-of (- owner 1))))
        (if (= s +ult-max+)
            (progn (mem-write 64 ea (thread-handle (- owner 1)) :le) 1)
            (progn (mem-write 64 ea (aref *ult-addr* s) :le) 2)))))

(defun ult-records-check (wt cap)
  (declare (type u64 wt cap))
  (cond ((and (= wt 0) (/= (wrap 32 cap) 0)) +ult-null+)
        (t (let ((r 0))
             (declare (type u64 r))
             (dotimes (i (wrap 32 cap)) (when (/= (mem-read 64 (+ wt (* 64 i)) :le) 64) (setq r +ult-invalid+)))
             r))))

(defun ult-records-write (obj wt cap)
  "the threads (not ulthreads) waiting on OBJ (value 1) or OBJ + 1 (value 2) to the records at WT"
  (declare (type u64 obj wt cap))
  (let ((n 0))
    (declare (type u64 n))
    (dotimes (i *thr-count*)
      (let ((o (aref *thr-wait-obj* i)))
        (when (and (< n (wrap 32 cap)) (= (aref *thr-state* i) +thr-blocked+) (= (aref *thr-wait-kind* i) +wait-ult+)
                   (or (= o obj) (= o (+ obj 1))))
          (let ((s (ult-self-of i)) (e (+ wt (* 64 n))))
            (when (= s +ult-max+)
              (guest-zero (wrap 32 e) 64)
              (mem-write 64 e 64 :le) (mem-write 64 (+ e 8) (thread-handle i) :le) (mem-write 32 (+ e 16) 1 :le)
              (mem-write 32 (+ e 20) (if (= o obj) 1 2) :le)
              (setq n (+ n 1)))))))
    nil))

(defun ult-info-head (info size obj s)
  (declare (type u64 info size obj) (type u32 s))
  (guest-zero (wrap 32 info) size)
  (mem-write 64 info size :le)
  (mem-write 64 (+ info 8) obj :le)
  (dotimes (k 32) (mem-write 8 (+ info 16 k) (aref *ult-name* (+ (* s 32) k))))
  nil)

;; the checks of an info call and its block's head -> the object's slot, or an error code (> +ult-max+)
(defun ult-info-begin (obj info wt cap kind size)
  (declare (type u64 obj info wt cap kind size))
  (let ((s (ult-find obj kind)))
    (cond ((or (= obj 0) (= info 0)) +ult-null+)
          ((and (= wt 0) (/= (wrap 32 cap) 0)) +ult-null+)
          ((= s +ult-max+) +ult-state+)
          ((/= (ult-records-check wt cap) 0) (ult-records-check wt cap))
          (t (ult-info-head info size obj s) s))))

(defhle "libSceUlt" "sceUltGetMutexInfo" :ret :i32 :args ((obj :addr) (info :addr) (wt :addr) (cap :u32))
  (let ((s (ult-info-begin obj info wt cap +ult-mutex+ 128)))
    (if (>= s +ult-max+)
        s
        (progn (mem-write 64 (+ info 48) (uf s 1) :le)
               (mem-write 32 (+ info 64) (ult-owner-write (+ info 56) (uf s 2)) :le)
               (mem-write 32 (+ info 68) (uf s 0) :le)
               (mem-write 32 (+ info 72) (if (= (logand (uf s 0) 1) 1) (uf s 3) 0) :le)
               (mem-write 32 (+ info 76) (uf s 4) :le)
               (ult-records-write obj wt cap)
               0))))
(defhle "libSceUlt" "sceUltGetConditionVariableInfo" :ret :i32 :args ((obj :addr) (info :addr) (wt :addr) (cap :u32))
  (let ((s (ult-info-begin obj info wt cap +ult-cond+ 128)))
    (if (>= s +ult-max+)
        s
        (progn (mem-write 64 (+ info 48) (uf s 0) :le)
               (mem-write 32 (+ info 56) (uf s 1) :le)
               (ult-records-write obj wt cap)
               0))))
(defhle "libSceUlt" "sceUltGetSemaphoreInfo" :ret :i32 :args ((obj :addr) (info :addr) (wt :addr) (cap :u32))
  (let ((s (ult-info-begin obj info wt cap +ult-sema+ 128)))
    (if (>= s +ult-max+)
        s
        (progn (mem-write 64 (+ info 48) (uf s 1) :le)
               (mem-write 32 (+ info 56) (uf s 0) :le)
               (mem-write 32 (+ info 60) (uf s 2) :le)
               (ult-records-write obj wt cap)
               0))))
(defhle "libSceUlt" "sceUltGetReaderWriterLockInfo" :ret :i32 :args ((obj :addr) (info :addr) (wt :addr) (cap :u32))
  (let ((s (ult-info-begin obj info wt cap +ult-rwlock+ 128)))
    (if (>= s +ult-max+)
        s
        (progn (mem-write 64 (+ info 48) (uf s 3) :le)
               (mem-write 32 (+ info 56) (cond ((/= (uf s 1) 0) 2) ((/= (uf s 0) 0) 1) (t 0)) :le)
               (mem-write 32 (+ info 60) (uf s 0) :le)
               (mem-write 32 (+ info 72) (ult-owner-write (+ info 64) (uf s 1)) :le)
               (mem-write 32 (+ info 76) (uf s 2) :le)
               (ult-records-write obj wt cap)
               0))))
(defhle "libSceUlt" "sceUltGetQueueInfo" :ret :i32 :args ((obj :addr) (info :addr) (wt :addr) (cap :u32))
  (let ((s (ult-info-begin obj info wt cap +ult-queue+ 256)))
    (if (>= s +ult-max+)
        s
        (progn (mem-write 64 (+ info 48) (uf s 1) :le)
               (mem-write 64 (+ info 56) (uf s 2) :le)
               (mem-write 64 (+ info 64) (uf s 0) :le)
               (mem-write 32 (+ info 72) (uf s 5) :le)
               (mem-write 32 (+ info 76) (uf s 6) :le)
               (mem-write 32 (+ info 80) (uf s 7) :le)
               (ult-records-write obj wt cap)
               0))))

(defhle "libSceUlt" "sceUltGetWaitingQueueResourcePoolInfo" :ret :i32 :args ((obj :addr) (info :addr))
  (let ((s (ult-find obj +ult-wpool+)))
    (cond ((or (= obj 0) (= info 0)) +ult-null+)
          ((= s +ult-max+) +ult-state+)
          (t (ult-info-head info 128 obj s)
             (mem-write 32 (+ info 48) (uf s 0) :le) (mem-write 32 (+ info 52) (uf s 0) :le)
             (mem-write 32 (+ info 56) (uf s 1) :le) (mem-write 32 (+ info 60) (uf s 1) :le)
             0))))
(defhle "libSceUlt" "sceUltGetQueueDataResourcePoolInfo" :ret :i32 :args ((obj :addr) (info :addr))
  (let ((s (ult-find obj +ult-dpool+)))
    (cond ((or (= obj 0) (= info 0)) +ult-null+)
          ((= s +ult-max+) +ult-state+)
          (t (let ((free 0) (k (uf s 5)))
               (declare (type u64 free k))
               (loop while (and (/= k +ult-none+) (< free (uf s 0)))
                     do (setq free (+ free 1) k (mem-read 32 (ult-link-ea s k) :le)))
               (ult-info-head info 128 obj s)
               (mem-write 64 (+ info 48) (uf s 3) :le)
               (mem-write 64 (+ info 56) (uf s 1) :le)
               (mem-write 32 (+ info 64) free :le)
               (mem-write 32 (+ info 68) (uf s 0) :le)
               (mem-write 32 (+ info 72) (if (> (uf s 2) (uf s 6)) (- (uf s 2) (uf s 6)) 0) :le)
               (mem-write 32 (+ info 76) (uf s 2) :le)
               0)))))
;; 256 bytes: the context attribute at 48 (0), the runtime at 56, a fiber's info at 64 (zero here)
(defhle "libSceUlt" "sceUltGetUlthreadInfo" :ret :i32 :args ((obj :addr) (info :addr))
  (let ((s (ult-find obj +ult-thread+)))
    (cond ((or (= obj 0) (= info 0)) +ult-null+)
          ((= s +ult-max+) +ult-state+)
          (t (ult-info-head info 256 obj s) (mem-write 64 (+ info 56) (uf s 1) :le) 0))))
;; (runtime *info *ulthreads capacity *workers capacity): the runtime has no worker threads of its own
;; here (its ulthreads are the scheduler's threads), so none is listed
(defhle "libSceUlt" "sceUltGetUlthreadRuntimeInfo" :ret :i32 :args ((rt :addr) (info :addr) (uts :addr) (ucap :u32) (wts :addr) (wcap :u32))
  (let ((s (ult-find rt +ult-runtime+)))
    (cond ((or (= rt 0) (= info 0)) +ult-null+)
          ((and (= uts 0) (/= (wrap 32 ucap) 0)) +ult-null+)
          ((and (= wts 0) (/= (wrap 32 wcap) 0)) +ult-null+)
          ((= s +ult-max+) +ult-state+)
          (t (let ((n 0))
               (declare (type u64 n))
               (when (and (/= (uf s 1) 0) (/= wts 0) (/= (wrap 32 wcap) 0))
                 (say 1 "ult: a runtime's worker threads asked for: none listed"))
               (dotimes (i *ult-n*)
                 (when (and (= (aref *ult-kind* i) +ult-thread+) (= (uf i 1) rt)
                            (/= (aref *thr-state* (uf i 0)) +thr-exited+))
                   (when (and (/= uts 0) (< n (wrap 32 ucap))) (mem-write 64 (+ uts (* 8 n)) (aref *ult-addr* i) :le))
                   (setq n (+ n 1))))
               (ult-info-head info 128 rt s)
               (mem-write 32 (+ info 48) n :le)
               (mem-write 32 (+ info 52) (uf s 0) :le)
               (mem-write 32 (+ info 56) (uf s 1) :le)
               0)))))

;;; ---- unimplemented exports (logged once via hle-todo-call) --------------------------------------
(defhle-todo "libSceUlt"
  "sceUltModuleInitialize" :ret :i32 :args ()
  "sceUltModuleFinalize" :ret :i32 :args ())
