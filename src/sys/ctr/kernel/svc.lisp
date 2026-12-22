;;;; svc.lisp - the SVCs: memory, threads, synchronization, handles, time, information, the IPC's door.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; (ctr-svc cpu n), the machine's hook (cpu.lisp): SVC N of the current
;;;; thread, its arguments and results in its registers as libctru's svc.s
;;;; passes them [SCARLETNX src/3ds/kernel/kernel.c] [3DBREW "SVC"]
;;;; (unverified against the console): R0 the result, R1 onwards the outputs.
;;;; The scheduler runs after each one (thread.lisp). An SVC the kit does not
;;;; have answers +R-NOT-IMPLEMENTED+, said once.

(in-package :sys.ctr.hle)

(declaim (type u32 *svc-unknown*))
(defparameter *svc-unknown* 0)

(defmacro r (n) `(aref (arm-r *cpu*) ,n))
(defun u64-of (lo hi) (declare (type u32 lo hi)) (logior lo (ash hi 32)))

;;; ---- memory -------------------------------------------------------------------------------------

(defconstant +mem-free+ 1)
(defconstant +mem-reserve+ 2)
(defconstant +mem-commit+ 3)
(defconstant +mem-map+ 4)
(defconstant +mem-unmap+ 5)
(defconstant +mem-protect+ 6)

(defun page-aligned-p (x) (declare (type u32 x)) (= (logand x #xFFF) 0))

(defun range-held-p (va size)
  "T when a page of [VA, VA + SIZE) is not plain memory that FREE may take: part of a MAP pair, or a memory
   block's mapping [SCARLETNX kernel.c, held]"
  (declare (type u32 va size))
  (let ((r nil))
    (dotimes (k (ash (+ size #xFFF) -12))
      (let ((st (ctr-page-state (+ va (* k +page+)))))
        (when (or (= st +ms-aliased+) (= st +ms-alias+) (= st +ms-shared+)) (setq r t))))
    r))

(defun mm-result (m)
  "the kernel's result of what CTR-ALIAS-MAP or CTR-ALIAS-UNMAP gave"
  (declare (type u32 m))
  (case m
    (0 +ok+)
    (1 +r-invalid-address+)
    (2 +r-invalid-state+)
    (3 +r-out-of-memory+)
    (t #xD8E007F5)))                          ; not a pair MAP made [SCARLETNX kernel.c, alias]

(defun svc-control-memory ()
  "ControlMemory(R0 operation, R1 address 0, R2 address 1, R3 size, R4 permissions) -> R1 the address"
  (let* ((op (r 0)) (kind (logand op #xFF)) (linear (logbitp 16 op)) (a0 (r 1)) (a1 (r 2)) (size (r 3))
         (perm (logand (r 4) 7)))
    (declare (type u32 op kind a0 a1 size perm))
    (cond ((not (page-aligned-p a0)) +r-misaligned-address+)
          ((not (page-aligned-p size)) +r-misaligned-size+)
          ((and (= kind +mem-commit+) linear)
           (if (= size 0)
               (progn (setf (r 1) a0) +ok+)
               (let ((va (fc-alloc-linear (if (= a0 0) 0 a0) size)))
                 (if (= va 0)
                     +r-out-of-memory+
                     (progn (ctr-map va size +ms-continuous+ perm) (host-mem-zero va size) (setf (r 1) va) +ok+)))))
          ((= kind +mem-commit+)
           (cond ((= size 0) (setf (r 1) a0) +ok+)
                 ((or (< a0 +heap-base+) (> (+ a0 size) +heap-end+)) +r-invalid-address+)
                 ((not (ctr-range-free-p a0 size)) +r-invalid-state+)
                 ((= (fc-alloc a0 size 0) 0) +r-out-of-memory+)
                 (t (ctr-map a0 size +ms-private+ perm) (host-mem-zero a0 size) (setf (r 1) a0) +ok+)))
          ((= kind +mem-reserve+)
           (cond ((= size 0) (setf (r 1) a0) +ok+)
                 ((or (< a0 +heap-base+) (> (+ a0 size) +heap-end+)) +r-invalid-address+)
                 ((not (ctr-range-free-p a0 size)) +r-invalid-state+)
                 (t (setf (r 1) a0) +ok+)))
          ((= kind +mem-free+)
           (cond ((= size 0) (setf (r 1) a0) +ok+)
                 ((and (ctr-range-mapped-p a0 size) (not (range-held-p a0 size)))
                  (fc-free a0 size) (ctr-unmap a0 size) (setf (r 1) a0) +ok+)
                 (t +r-invalid-state+)))
          ((= kind +mem-protect+)
           (cond ((= size 0) +ok+)
                 ((ctr-range-mapped-p a0 size) (ctr-protect a0 size perm) +ok+)
                 (t +r-invalid-state+)))
          ;; MAP and UNMAP write no address out; the target shows the source's pages (mem.lisp, aliases)
          ((or (= kind +mem-map+) (= kind +mem-unmap+))
           (cond ((not (page-aligned-p a1)) +r-misaligned-address+)
                 ((= size 0) +ok+)
                 ((= kind +mem-map+) (mm-result (ctr-alias-map a0 a1 size (logand perm 3))))
                 (t (mm-result (ctr-alias-unmap a0 a1 size (logand perm 3))))))
          (t +r-invalid-combination+))))

(defun query-memory-at (addr)
  "Query memory region containing ADDR -> writes R1 base, R2 size, R3 permissions, R4 state, R5 page flags"
  (declare (type u32 addr))
  (let* ((a (logand addr #xFFFFF000)) (st (ctr-page-state a)) (pm (ctr-page-perm a)) (lo a) (hi a))
    (declare (type u32 a st pm lo hi))
    (loop while (and (> lo 0) (= (ctr-page-state (- lo +page+)) st) (= (ctr-page-perm (- lo +page+)) pm))
          do (setq lo (- lo +page+)))
    (loop while (and (< hi #x3FFFF000) (= (ctr-page-state (+ hi +page+)) st) (= (ctr-page-perm (+ hi +page+)) pm))
          do (setq hi (+ hi +page+)))
    (setf (r 1) lo (r 2) (+ (- hi lo) +page+) (r 3) pm (r 4) st (r 5) 0)
    +ok+))

(defun svc-query-memory ()
  "QueryMemory(R2 address) -> R1 base, R2 size, R3 permissions, R4 state, R5 page flags"
  (query-memory-at (r 2)))

(defun svc-query-process-memory ()
  "QueryProcessMemory(R2 process, R3 address) -> R1 base, R2 size, R3 permissions, R4 state, R5 page flags"
  (if (= (handle-of-kind (r 2) +o-process+) 0)
      +r-invalid-handle+
      (query-memory-at (r 3))))

(defun svc-control-process-memory ()
  "ControlProcessMemory(R0 process, R1 addr0, R2 addr1, R3 size, R4 op, R5 perm)"
  (let* ((proc (r 0)) (a0 (r 1)) (a1 (r 2)) (size (r 3)) (kind (logand (r 4) #xFF)) (perm (logand (r 5) 7)))
    (declare (type u32 proc a0 a1 size kind perm))
    (cond ((= (handle-of-kind proc +o-process+) 0) +r-invalid-handle+)
          ((not (page-aligned-p a0)) +r-misaligned-address+)
          ((not (page-aligned-p size)) +r-misaligned-size+)
          ((= kind +mem-protect+)
           (cond ((= size 0) +ok+)
                 ((ctr-range-mapped-p a0 size) (ctr-protect a0 size perm) +ok+)
                 (t +r-invalid-state+)))
          ((or (= kind +mem-map+) (= kind +mem-unmap+))
           (cond ((not (page-aligned-p a1)) +r-misaligned-address+)
                 ((= size 0) +ok+)
                 ((= kind +mem-map+) (mm-result (ctr-alias-map a0 a1 size (logand perm 3))))
                 (t (mm-result (ctr-alias-unmap a0 a1 size (logand perm 3))))))
          ((= kind +mem-commit+)
           (cond ((= size 0) +ok+)
                 ((or (< a0 +heap-base+) (> (+ a0 size) +heap-end+)) +r-invalid-address+)
                 ((not (ctr-range-free-p a0 size)) +r-invalid-state+)
                 ((= (fc-alloc a0 size 0) 0) +r-out-of-memory+)
                 (t (ctr-map a0 size +ms-private+ perm) (host-mem-zero a0 size) +ok+)))
          ((= kind +mem-reserve+)
           (cond ((= size 0) +ok+)
                 ((or (< a0 +heap-base+) (> (+ a0 size) +heap-end+)) +r-invalid-address+)
                 ((not (ctr-range-free-p a0 size)) +r-invalid-state+)
                 (t +ok+)))
          ((= kind +mem-free+)
           (cond ((= size 0) +ok+)
                 ((and (ctr-range-mapped-p a0 size) (not (range-held-p a0 size)))
                  (fc-free a0 size) (ctr-unmap a0 size) +ok+)
                 (t +r-invalid-state+)))
          (t +r-invalid-combination+))))

;;; ---- memory blocks -------------------------------------------------------------------------------

(defun block-new (va size phys other)
  "a memory block object of SIZE bytes: at VA (the application's own memory), or of PHYS's pages -> its
   slot, 0 when the table is full"
  (declare (type u32 va size phys other))
  (let ((o (obj-new +o-block+)))
    (unless (= o 0) (setf (oa o) va (ob o) size (oc o) phys (od o) other))
    o))

(defun block-va (o)
  "where block O is in the application's space for a service writing it: the application's own memory it was
   made over, or the linear address of the system's pages it was made of"
  (declare (type u32 o))
  (if (/= (oa o) 0) (oa o) (fc-linear (ash (- (oc o) +fcram-phys+) -12))))

(defun block-sys (size)
  "a block of SIZE bytes of the system's FCRAM, for a service, mapped where the application first maps it
   -> its slot, 0 when none is left. Its pages are zero: a service writes them from now on, at the address it
   is mapped at, and each of its mappings shows them"
  (declare (type u32 size))
  (let ((p (fc-alloc-sys size)) (n (* +page+ (ceiling size +page+))))
    (declare (type u32 p n))
    (if (= p 0) 0 (progn (host-mem-zero (fc-linear (ash (- p +fcram-phys+) -12)) n) (block-new 0 n p 3)))))

(defun block-perm-p (p allow-dontcare)
  (declare (type u32 p allow-dontcare))
  (or (<= p 3) (and (= allow-dontcare 1) (= p #x10000000))))

(defun svc-create-memory-block ()
  "CreateMemoryBlock(R0 others' permissions, R1 address, R2 size, R3 own permissions) -> R1 the handle"
  (let ((a (r 1)) (size (r 2)) (my-perm (r 3)) (other-perm (r 0)))
    (declare (type u32 a size my-perm other-perm))
    (cond ((not (page-aligned-p a)) +r-misaligned-address+)
          ((or (= size 0) (not (page-aligned-p size))) +r-misaligned-size+)
          ((or (not (block-perm-p my-perm 0)) (not (block-perm-p other-perm 1))) +r-invalid-combination+)
          ((and (/= a 0) (not (ctr-range-mapped-p a size))) +r-invalid-address+)
          (t (let ((o (if (= a 0) (block-sys size) (block-new a size 0 other-perm))))
               (declare (type u32 o))
               (if (= o 0)
                   +r-out-of-memory+
                   (progn
                     (when (= a 0) (setf (od o) other-perm))
                     (let ((h (obj-handle o)))
                       (if (= h 0) +r-out-of-handles+ (progn (setf (r 1) h) +ok+))))))))))

(defun block-show (o a)
  "the pages of block O at A: an alias of the system's pages it has, or of the pages behind the application's
   memory it was made over -> 1, or 0 when they have no FCRAM behind them"
  (declare (type u32 o a))
  (if (= (oc o) 0)
      (ctr-mirror a (oa o) (ob o))
      (progn (fc-show a (ash (- (oc o) +fcram-phys+) -12) (ash (ob o) -12)) 1)))

(defun svc-map-memory-block ()
  "MapMemoryBlock(R0 handle, R1 address, R2 own permissions, R3 others'). A block mapped at a second address
   shows the same pages (mem.lisp, aliases)"
  (let* ((o (handle-of-kind (r 0) +o-block+))
         ;; address 0: a block of the system's pages goes to their linear heap address, where a service
         ;; that gives one (APT's shared font) says it is [SCARLETNX src/3ds/services/font.c] (unverified)
         (a (if (and (= (r 1) 0) (/= o 0) (/= (oc o) 0)) (+ *linear-base* (- (oc o) +fcram-phys+)) (r 1))))
    (declare (type u32 o a))
    (cond ((= o 0) +r-invalid-handle+)
          ((or (not (block-perm-p (r 2) 0)) (not (block-perm-p (r 3) 1))) +r-invalid-combination+)
          ((and (= (oc o) 0) (/= (od o) #x10000000) (/= (r 3) #x10000000) (/= (r 3) (od o)))
           +r-invalid-combination+)
          ((not (page-aligned-p a)) +r-misaligned-address+)
          ((= (oa o) a) +ok+)
          ((= a 0) +r-invalid-address+)
          ((and (not (linear-p a)) (or (< a +heap-base+) (> (ob o) (- #x20000000 (min a #x20000000)))))
           +r-invalid-address+)
          ((not (ctr-range-free-p a (ob o))) +r-invalid-state+)
          ;; the system's block mapped first: its address. A second address: an entry of the table
          ((and (/= (oc o) 0) (= (oa o) 0))
           (setf (oa o) a)
           (block-show o a)
           (ctr-map a (ob o) +ms-shared+ (logand (r 2) 7))
           +ok+)
          ((not (view-free-p)) +r-out-of-memory+)
          ((= (block-show o a) 0) +r-invalid-state+)
          (t (view-add a (ob o) o)
             (ctr-map a (ob o) +ms-shared+ (logand (r 2) 7))
             +ok+))))

(defun svc-unmap-memory-block ()
  "UnmapMemoryBlock(R0 handle, R1 address). The system's block keeps its address while another mapping lives:
   that mapping's"
  (let* ((o (handle-of-kind (r 0) +o-block+)) (a (r 1)) (v (if (= o 0) +views+ (view-find a o))))
    (declare (type u32 o a v))
    (cond ((= o 0) +r-invalid-handle+)
          ((< v +views+)
           (ctr-unmirror a (ob o)) (ctr-unmap a (ob o)) (setf (aref *view-size* v) 0)
           +ok+)
          ((or (= (oc o) 0) (/= (oa o) a)) +r-invalid-address+)
          (t (ctr-unmirror a (ob o)) (ctr-unmap a (ob o))
             (let ((w (view-find 0 o)))
               (declare (type u32 w))
               (if (= w +views+)
                   (setf (oa o) 0)
                   (setf (oa o) (aref *view-va* w) (aref *view-size* w) 0)))
             +ok+))))

;;; ---- threads ---------------------------------------------------------------------------------------

(defun svc-create-thread ()
  "CreateThread(R0 priority, R1 entry, R2 argument, R3 stack top, R4 processor) -> R1 the handle"
  (let ((prio (r 0)))
    (cond ((> prio #x3F) +r-out-of-range+)
          ((< prio #x18) +r-not-authorized+)
          (t (let ((i (thread-new prio (r 1) (r 2) (r 3))))
               (if (= i 32)
                   +r-out-of-memory+
                   (let ((h (handle-new (aref *t-obj* i))))
                     (say 2 "ctr: thread " (udec (aref *t-id* i)) " at " (hex (r 1) 8) " priority " (hex prio 2)
                          " core " (hex (r 4) 1))
                     (if (= h 0) +r-out-of-handles+ (progn (setf (r 1) h) +ok+)))))))))

(defun svc-sleep-thread ()
  "SleepThread(R0, R1 nanoseconds): 0 or negative yields"
  (let ((ns (u64-of (r 0) (r 1))))
    (if (or (= ns 0) (logbitp 63 ns))
        (yield)
        (progn (setf (aref *t-wait-n* *cur*) 0) (block-current +w-sleep+ (deadline ns))))
    +ok+))

(defun thread-of-handle (h)
  "the thread handle H names -> its index, 32 for none"
  (declare (type u32 h))
  (let ((o (handle-of-kind h +o-thread+))) (if (= o 0) 32 (oa o))))

(defun svc-get-thread-priority ()
  (let ((i (thread-of-handle (r 1))))
    (if (= i 32) +r-invalid-handle+ (progn (setf (r 1) (aref *t-prio* i)) +ok+))))

(defun svc-set-thread-priority ()
  (let ((i (thread-of-handle (r 0))))
    (cond ((= i 32) +r-invalid-handle+)
          ((> (r 1) #x3F) +r-out-of-range+)
          (t (setf (aref *t-prio* i) (r 1)) +ok+))))

(defun svc-get-process-affinity-mask ()
  "GetProcessAffinityMask(R0 out_mask, R1 proc, R2 processor_count)"
  (let ((out (r 0)) (proc (r 1)) (cnt (r 2)))
    (declare (type u32 out proc cnt))
    (cond ((= (handle-of-kind proc +o-process+) 0) +r-invalid-handle+)
          ((or (= cnt 0) (> cnt 4)) +r-out-of-range+)
          ((= out 0) +r-invalid-address+)
          (t (wr8 out *proc-affinity*) +ok+))))

(defun svc-set-process-affinity-mask ()
  "SetProcessAffinityMask(R0 proc, R1 mask_ptr, R2 processor_count)"
  (let ((proc (r 0)) (ptr (r 1)) (cnt (r 2)))
    (declare (type u32 proc ptr cnt))
    (cond ((= (handle-of-kind proc +o-process+) 0) +r-invalid-handle+)
          ((or (= cnt 0) (> cnt 4)) +r-out-of-range+)
          ((= ptr 0) +r-invalid-address+)
          (t (let ((m (logand (rd8 ptr) #x0F)))
               (declare (type u32 m))
               (if (= m 0) +r-invalid-combination+
                   (progn (setq *proc-affinity* m) +ok+)))))))

(defun svc-get-process-ideal-processor ()
  "GetProcessIdealProcessor(R1 proc) -> R1 processor_id"
  (if (= (handle-of-kind (r 1) +o-process+) 0)
      +r-invalid-handle+
      (progn (setf (r 1) *proc-ideal-cpu*) +ok+)))

(defun svc-set-process-ideal-processor ()
  "SetProcessIdealProcessor(R0 proc, R1 processor_id)"
  (cond ((= (handle-of-kind (r 0) +o-process+) 0) +r-invalid-handle+)
        ((>= (r 1) 4) +r-out-of-range+)
        (t (setq *proc-ideal-cpu* (r 1)) +ok+)))

(defun svc-get-thread-affinity-mask ()
  "GetThreadAffinityMask(R0 out_mask, R1 thread, R2 processor_count)"
  (let ((out (r 0)) (i (thread-of-handle (r 1))) (cnt (r 2)))
    (declare (type u32 out i cnt))
    (cond ((= i 32) +r-invalid-handle+)
          ((or (= cnt 0) (> cnt 4)) +r-out-of-range+)
          ((= out 0) +r-invalid-address+)
          (t (wr8 out (aref *t-affinity* i)) +ok+))))

(defun svc-set-thread-affinity-mask ()
  "SetThreadAffinityMask(R0 thread, R1 mask_ptr, R2 processor_count)"
  (let ((i (thread-of-handle (r 0))) (ptr (r 1)) (cnt (r 2)))
    (declare (type u32 i ptr cnt))
    (cond ((= i 32) +r-invalid-handle+)
          ((or (= cnt 0) (> cnt 4)) +r-out-of-range+)
          ((= ptr 0) +r-invalid-address+)
          (t (let ((m (logand (rd8 ptr) #x0F)))
               (declare (type u32 m))
               (if (= m 0) +r-invalid-combination+
                   (progn (setf (aref *t-affinity* i) m) +ok+)))))))

(defun svc-get-thread-ideal-processor ()
  "GetThreadIdealProcessor(R1 thread) -> R1 processor_id"
  (let ((i (thread-of-handle (r 1))))
    (if (= i 32) +r-invalid-handle+ (progn (setf (r 1) (aref *t-ideal-cpu* i)) +ok+))))

(defun svc-set-thread-ideal-processor ()
  "SetThreadIdealProcessor(R0 thread, R1 processor_id)"
  (let ((i (thread-of-handle (r 0))))
    (cond ((= i 32) +r-invalid-handle+)
          ((>= (r 1) 4) +r-out-of-range+)
          (t (setf (aref *t-ideal-cpu* i) (r 1)) +ok+))))

(defun svc-cancel-synchronization ()
  "CancelSynchronization(R0 thread): wakes a thread blocked in WaitSynchronization1/N or ArbitrateAddress"
  (let ((i (thread-of-handle (r 0))))
    (declare (type u32 i))
    (if (= i 32)
        +r-invalid-handle+
        (progn
          (when (and (= (aref *t-state* i) +t-waiting+)
                     (or (= (aref *t-wait-kind* i) +w-sync+)
                         (= (aref *t-wait-kind* i) +w-arbiter+)
                         (= (aref *t-wait-kind* i) +w-reply-recv+)))
            (wake i +r-sync-cancelled+ #xFFFFFFFF))
          +ok+))))

;;; ---- synchronization objects ---------------------------------------------------------------------

(defun made (o)
  "a new object O as a handle in R1 -> a result"
  (declare (type u32 o))
  (if (= o 0)
      +r-out-of-memory+
      (let ((h (obj-handle o))) (if (= h 0) +r-out-of-handles+ (progn (setf (r 1) h) +ok+)))))

(defun svc-create-mutex ()
  "CreateMutex(R1 locked) -> R1"
  (let ((o (obj-new +o-mutex+)))
    (when (and (/= o 0) (/= (r 1) 0)) (setf (oa o) (+ *cur* 1) (ob o) 1))
    (made o)))

(defun svc-release-mutex ()
  (let ((o (handle-of-kind (r 0) +o-mutex+)))
    (cond ((= o 0) +r-invalid-handle+)
          ((/= (oa o) (+ *cur* 1)) #xD8E0041F)                 ; not its owner
          (t (setf (ob o) (- (ob o) 1))
             (when (= (ob o) 0) (setf (oa o) 0) (wake-waiters o))
             +ok+))))

(defun svc-create-semaphore ()
  "CreateSemaphore(R1 initial, R2 maximum) -> R1"
  (if (or (logbitp 31 (r 1)) (logbitp 31 (r 2)) (= (r 2) 0) (> (r 1) (r 2)))
      +r-out-of-range+
      (let ((o (obj-new +o-semaphore+)))
        (unless (= o 0) (setf (oa o) (r 1) (ob o) (r 2)))
        (made o))))

(defun svc-release-semaphore ()
  "ReleaseSemaphore(R1 handle, R2 count) -> R1 the count before"
  (let ((o (handle-of-kind (r 1) +o-semaphore+)) (n (r 2)))
    (cond ((= o 0) +r-invalid-handle+)
          ((or (logbitp 31 n) (> n (- (ob o) (oa o)))) +r-out-of-range+)
          (t (setf (r 1) (oa o) (oa o) (+ (oa o) n)) (wake-waiters o) +ok+))))

(defun svc-create-event (kind)
  "CreateEvent / CreateTimer(R1 reset type) -> R1"
  (declare (type u32 kind))
  (if (> (r 1) 2)
      +r-out-of-range+
      (let ((o (obj-new kind)))
        (unless (= o 0) (setf (ob o) (r 1)))
        (made o))))

(defun svc-signal-event ()
  (let ((o (handle-of-kind (r 0) +o-event+)))
    (if (= o 0) +r-invalid-handle+ (progn (setf (oa o) 1) (wake-waiters o) +ok+))))

(defun svc-clear (kind)
  (declare (type u32 kind))
  (let ((o (handle-of-kind (r 0) kind)))
    (if (= o 0) +r-invalid-handle+ (progn (setf (oa o) 0) +ok+))))

(defun svc-set-timer ()
  "SetTimer(R0 handle, R2:R3 initial, R1:R4 interval: nanoseconds)"
  (let ((o (handle-of-kind (r 0) +o-timer+)) (initial (u64-of (r 2) (r 3))) (every (u64-of (r 1) (r 4))))
    (cond ((= o 0) +r-invalid-handle+)
          ((or (logbitp 63 initial) (logbitp 63 every)) +r-out-of-range+)
          (t (setf (aref *obj-at* o) (+ *ticks* (max 1 (ns-ticks initial)))
                   (aref *obj-every* o) (if (= every 0) 0 (max 1 (ns-ticks every))))
             +ok+))))

(defun svc-cancel-timer ()
  (let ((o (handle-of-kind (r 0) +o-timer+)))
    (if (= o 0) +r-invalid-handle+ (progn (setf (aref *obj-at* o) 0) +ok+))))

;;; ---- the address arbiter -------------------------------------------------------------------------

(defun arbiter-signal (o addr count)
  "up to COUNT (negative: all) of the threads waiting on ADDR of arbiter O woken, by priority"
  (declare (type u32 o addr count))
  (let ((left (if (logbitp 31 count) 64 count)) (go t))
    (declare (type u32 left))
    (loop while (and go (> left 0))
          do (let ((best 32))
               (declare (type u32 best))
               (dotimes (i 32)
                 (when (and (= (aref *t-state* i) +t-waiting+) (= (aref *t-wait-kind* i) +w-arbiter+)
                            (= (aref *t-arb-addr* i) addr) (= (aref *t-arb-obj* i) o)
                            (or (= best 32) (< (aref *t-prio* i) (aref *t-prio* best))
                                (and (= (aref *t-prio* i) (aref *t-prio* best))
                                     (< (aref *t-wait-seq* i) (aref *t-wait-seq* best)))))
                   (setq best i)))
               (if (= best 32)
                   (setq go nil)
                   (progn (wake best +ok+ 0) (setq left (- left 1)))))))
  nil)

(defun svc-arbitrate-address ()
  "ArbitrateAddress(R0 arbiter, R1 address, R2 type, R3 value, R4:R5 timeout): 0 signal, 1 wait if less
   than, 2 decrement and wait if less than, 3 and 4 the same with a timeout"
  (let ((o (handle-of-kind (r 0) +o-arbiter+)) (addr (r 1)) (type (r 2)) (value (r 3)))
    (cond ((= o 0) +r-invalid-handle+)
          ((= type 0) (arbiter-signal o addr value) +ok+)
          ((> type 4) +r-invalid-combination+)
          ((not (ctr-range-mapped-p addr 4)) +r-invalid-address+)
          (t (let ((m (rd32 addr)))
               (if (< (sext 32 m) (sext 32 value))
                   (progn
                     (when (or (= type 2) (= type 4)) (wr32 addr (wrap 32 (- m 1))))
                     (let ((ns (if (>= type 3) (u64-of (r 4) (r 5)) #xFFFFFFFFFFFFFFFF)))
                       (if (and (>= type 3) (= ns 0))
                           +r-timed-out+
                           (progn
                             (setf (aref *t-arb-addr* *cur*) addr (aref *t-arb-obj* *cur*) o (aref *t-wait-n* *cur*) 0)
                             (block-current +w-arbiter+ (if (>= type 3) (deadline ns) 0))
                             +ok+))))
                   +ok+))))))

;;; ---- waits ----------------------------------------------------------------------------------------

(defun wait-begin (n wait-all ns)
  "the current thread's wait on its N objects (*T-WOBJ*): through now when it can, a timeout of 0 or
   blocked -> the SVC's result, R1 written"
  (declare (type u32 n wait-all) (type u64 ns))
  (let ((i *cur*))
    (setf (aref *t-wait-n* i) n (aref *t-wait-all* i) wait-all)
    (let ((k (wait-ready-index i)))
      (cond ((/= k #xFFFFFFFF)
             (if (= wait-all 1)
                 (dotimes (j n) (acquire (wobj i j) i))
                 (acquire (wobj i k) i))
             (setf (r 1) k)
             +ok+)
            ((= ns 0) (setf (r 1) #xFFFFFFFF) +r-timed-out+)
            (t (block-current +w-sync+ (deadline ns)) +ok+)))))

(defun svc-wait1 ()
  "WaitSynchronization1(R0 handle, R2:R3 timeout)"
  (let ((o (handle-obj (r 0))))
    (if (= o 0)
        +r-invalid-handle+
        (progn (setf (aref *t-wobj* (* *cur* +max-wait+)) o)
               (wait-begin 1 0 (u64-of (r 2) (r 3)))))))

(defun svc-wait-n ()
  "WaitSynchronizationN(R1 handles, R2 count, R3 wait for all, R0:R4 timeout) -> R1 the index"
  (let ((n (r 2)) (bad 0))
    (declare (type u32 bad))
    (cond ((> n +max-wait+) +r-out-of-range+)
          ((and (> n 0) (not (ctr-range-mapped-p (r 1) (* n 4)))) +r-invalid-address+)
          (t (dotimes (k n)
               (let ((o (handle-obj (rd32 (+ (r 1) (* 4 k))))))
                 (if (= o 0) (setq bad 1) (setf (aref *t-wobj* (+ (* *cur* +max-wait+) k)) o))))
             (if (= bad 1)
                 +r-invalid-handle+
                 (wait-begin n (if (= (r 3) 0) 0 1) (u64-of (r 0) (r 4))))))))

;;; ---- handles and information ----------------------------------------------------------------------

(defun svc-duplicate-handle ()
  (let ((o (handle-obj (r 1))))
    (if (= o 0)
        +r-invalid-handle+
        (let ((h (handle-new o))) (if (= h 0) +r-out-of-handles+ (progn (setf (r 1) h) +ok+))))))

(defun put-u64 (lo-reg value)
  (declare (type u32 lo-reg) (type u64 value))
  (setf (aref (arm-r *cpu*) lo-reg) (wrap 32 value) (aref (arm-r *cpu*) (+ lo-reg 1)) (ash value -32))
  nil)

(defun svc-get-handle-info ()
  "GetHandleInfo(R1 handle, R2 type) -> R1:R2: 0 the tick a process was created at, 0 here since the
   process starts the clock (cpu.lisp's *ticks*), and 0 for another object; 1 the object's references
   but the one asked through; 2 and #x32107 0; another type is refused [AZAHAR]. 0 with a refusal"
  (let ((o (handle-obj (r 1))) (type (r 2)))
    (put-u64 1 0)
    (cond ((= o 0) +r-invalid-handle+)
          ((= type 1) (put-u64 1 (- (max 1 (aref *obj-refs* o)) 1)) +ok+)
          ((or (= type 0) (= type 2) (= type #x32107)) +ok+)
          (t +r-invalid-enum+))))

(defun svc-get-thread-info ()
  "GetThreadInfo(R1 thread, R2 type) -> R1:R2: #x10000 the thread's TLS address (its TPIDRURO); another
   type is refused [AZAHAR] [SCARLETNX]. 0 with a refusal"
  (let ((i (thread-of-handle (r 1))) (type (r 2)))
    (put-u64 1 0)
    (cond ((= i 32) +r-invalid-handle+)
          ((/= type #x10000) +r-invalid-enum+)
          (t (put-u64 1 (tls-of i)) +ok+))))

(defun svc-get-system-info ()
  "GetSystemInfo(R1 type, R2 parameter) -> R1:R2 [AZAHAR] [SCARLETNX]: type 0 the memory a region uses (0 all of
   them, 1 the application's; the system's and the base's hold none here), 26 the processes the system started
   (5); Luma3DS's 10000h, parameter 80h the application region's size and 201h 1 on a New 3DS (0: the kit is an
   Old 3DS); 10001h, a New 3DS's information, refused on an Old 3DS. Another type gives 0. 0 with a refusal"
  (let ((type (r 1)) (p (r 2)))
    (put-u64 1 0)
    (cond ((= type 0) (when (<= p 1) (put-u64 1 (fc-used))) +ok+)
          ((= type 26) (put-u64 1 5) +ok+)
          ((= type #x10000)
           (cond ((= p 0) (put-u64 1 #x0D000000))
                 ((= p #x80) (put-u64 1 *app-size*)))
           +ok+)
          ((= type #x10001) +r-invalid-enum+)
          (t +ok+))))

(defun segment-bytes (i)
  "the process's segment I's size (0 text, 1 read-only, 2 data with its BSS), in whole pages"
  (declare (type u32 i))
  (+ (* (aref *seg-pages* i) +page+) (if (= i 2) (* +page+ (ceiling *bss-size* +page+)) 0)))

(defun svc-get-process-info ()
  "GetProcessInfo(R1 process, R2 type) -> R1:R2 [AZAHAR] [SCARLETNX]: 0 and 2 the memory used, 20 the physical
   address less the virtual one of the linear heap, 21 to 23 (QTM's) not implemented; Luma3DS's 10000h the code
   set's name (its 8 bytes), 10001h the title ID, 10002h to 10004h the text, read-only and data segments' sizes
   (the data's with its BSS), 10005h to 10007h their addresses; 1 and 3 to 8 give 0, another type is refused.
   0 with a refusal"
  (let ((type (r 2)) (process (handle-of-kind (r 1) +o-process+)))
    ;; both read before R1:R2 is cleared for the answer
    (put-u64 1 0)
    (cond ((= process 0) +r-invalid-handle+)
          ((or (= type 0) (= type 2)) (put-u64 1 (fc-used)) +ok+)
          ((= type 20) (put-u64 1 (wrap 32 (- +fcram-phys+ *linear-base*))) +ok+)
          ((and (>= type 21) (<= type 23)) +r-not-implemented+)
          ((= type #x10000) (put-u64 1 *code-name*) +ok+)
          ((= type #x10001) (put-u64 1 *title-id*) +ok+)
          ((and (>= type #x10002) (<= type #x10004)) (put-u64 1 (segment-bytes (- type #x10002))) +ok+)
          ((and (>= type #x10005) (<= type #x10007)) (put-u64 1 (aref *seg-addr* (- type #x10005))) +ok+)
          ((<= type 8) +ok+)
          (t +r-invalid-enum+))))

(defun limit-value (name current)
  "a resource's limit (CURRENT 0) or its use: 0 priority, 1 memory, 2 threads, 3 events, 4 mutexes,
   5 semaphores, 6 timers, 7 shared memory, 8 address arbiters, 9 CPU time"
  (declare (type u32 name current))
  (if (= current 0)
      (case name (0 #x18) (1 *app-size*) (2 +max-threads+) (9 80) (t 512))
      (case name (0 #x18) (1 (fc-used)) (2 (live-threads)) (t *objects-live*))))

(defun svc-limit-values (current)
  "GetResourceLimitLimitValues / CurrentValues(R0 values, R1 limit, R2 names, R3 count): a limit's names are
   0 to 9, another refused [SCARLETNX]; a handle of another kind is refused"
  (declare (type u32 current))
  (if (= (handle-of-kind (r 1) +o-limit+) 0)
      +r-invalid-handle+
      (let ((res +ok+))
        (declare (type u32 res))
        (dotimes (k (r 3))
          (let ((name (rd32 (+ (r 2) (* 4 k)))))
            (cond ((/= res +ok+) nil)
                  ((and (= current 0) (>= name 10)) (setq res +r-invalid-enum+))
                  (t (wr64 (+ (r 0) (* 8 k)) (limit-value name current))))))
        res)))

(defconstant +debug-text-max+ 4096)     ; the longest OutputDebugString the log takes

(defun svc-output-debug-string ()
  "OutputDebugString(R0 text, R1 length): the text to its first NUL in the log. A negative length writes
   nothing [AZAHAR]; text not all mapped is refused [SCARLETNX]; past +DEBUG-TEXT-MAX+ bytes it is cut, and
   the line says so"
  (let ((n (min (r 1) +debug-text-max+)) (used 0))
    (declare (type u32 n used))
    (cond ((logbitp 31 (r 1)) +ok+)
          ((and (> n 0) (not (ctr-range-mapped-p (r 0) n))) +r-invalid-address+)
          (t (loop while (and (< used n) (/= (rd8 (+ (r 0) used)) 0)) do (setq used (+ used 1)))
             (when (> used 0)
               (if (and (= used +debug-text-max+) (> (r 1) used))
                   (say 1 "ctr: debug: " (text (r 0) used) " (cut: " (udec used) " of its " (udec (r 1)) " bytes)")
                   (say 1 "ctr: debug: " (text (r 0) used))))
             +ok+))))

(defun svc-break ()
  "Break(R0 reason): 3 and 4 (USERBREAK_LOAD_RO, UNLOAD_RO) tell a debugger that ldr:ro loaded or unloaded a CRO,
   and with none attached they return [SCARLETNX] [AZAHAR]; another reason (0 panic, 1 assert, 2 user) ends the
   run"
  (if (or (= (r 0) 3) (= (r 0) 4))
      +ok+
      (svc-break-stop)))

(defun svc-break-stop ()
  (say 0 "ctr: the program called Break (" (hex (r 0) 1) ") at " (hex (arm-pc *cpu*) 8) ", lr " (hex (r 14) 8))
  (say-regs)
  (setq *cpu-faulted* 1)
  (cpu-stop 1)
  +ok+)

(defun svc-open-process ()
  "OpenProcess(R1 process_id) -> R1 handle"
  (if (/= (r 1) #x10)
      (progn (setf (r 1) 0) +r-not-found+)
      (let ((h (handle-new *process-obj*)))
        (declare (type u32 h))
        (setf (r 1) h)
        (if (= h 0) +r-out-of-handles+ +ok+))))

(defun svc-open-thread ()
  "OpenThread(R1 process, R2 thread_id) -> R1 handle"
  (let ((proc (handle-of-kind (r 1) +o-process+)) (tid (r 2)) (found 32))
    (declare (type u32 proc tid found))
    (cond ((= proc 0) (setf (r 1) 0) +r-invalid-handle+)
          (t (dotimes (i 32)
               (when (and (= found 32) (/= (aref *t-state* i) +t-free+) (= (aref *t-id* i) tid))
                 (setq found i)))
             (if (= found 32)
                 (progn (setf (r 1) 0) +r-not-found+)
                 (let ((h (handle-new (aref *t-obj* found))))
                   (declare (type u32 h))
                   (setf (r 1) h)
                   (if (= h 0) +r-out-of-handles+ +ok+)))))))

(defun svc-get-thread-context ()
  "GetThreadContext(R0 out_ctx, R1 thread): writes ARM11 ThreadContext (#xCC bytes: r0..r15, cpsr, d0..d15, fpscr, fpexc)"
  (let ((ptr (r 0)) (i (thread-of-handle (r 1))))
    (declare (type u32 ptr i))
    (cond ((= i 32) +r-invalid-handle+)
          ((not (ctr-range-mapped-p ptr #xCC)) +r-invalid-address+)
          (t (let ((live (and (= i *cur*) (= *cur-live* 1))) (b (* i 16)) (db (* i 32)))
               (declare (type u32 b db))
               (dotimes (k 15)
                 (wr32 (+ ptr (* k 4)) (if live (aref (arm-r *cpu*) k) (aref *t-r* (+ b k)))))
               (wr32 (+ ptr 60) (if live (arm-pc *cpu*) (aref *t-r* (+ b 15))))
               (wr32 (+ ptr 64) (if live (arm-cpsr *cpu*) (aref *t-cpsr* i)))
               (dotimes (k 16)
                 (wr64 (+ ptr 68 (* k 8)) (if live (aref (arm-d *cpu*) k) (aref *t-d* (+ db k)))))
               (wr32 (+ ptr #xC4) (if live (arm-fpscr *cpu*) (aref *t-fpscr* i)))
               (wr32 (+ ptr #xC8) 0)
               +ok+)))))

(defun svc-get-process-list ()
  "GetProcessList(R1 out_pids, R2 max_count) -> R1 count"
  (let ((ptr (r 1)) (lim (r 2)))
    (declare (type u32 ptr lim))
    (cond ((logbitp 31 lim) (setf (r 1) 0) +r-out-of-range+)
          ((and (> lim 0) (not (ctr-range-mapped-p ptr 4))) (setf (r 1) 0) +r-invalid-address+)
          (t (when (> lim 0) (wr32 ptr #x10))
             (setf (r 1) 1)
             +ok+))))

(defun svc-get-thread-list ()
  "GetThreadList(R1 out_tids, R2 max_count, R3 process) -> R1 count"
  (let ((ptr (r 1)) (lim (r 2)) (proc (handle-of-kind (r 3) +o-process+)) (total 0) (written 0))
    (declare (type u32 ptr lim proc total written))
    (cond ((= proc 0) (setf (r 1) 0) +r-invalid-handle+)
          ((logbitp 31 lim) (setf (r 1) 0) +r-out-of-range+)
          ((and (> lim 0) (not (ctr-range-mapped-p ptr (* (min lim 32) 4)))) (setf (r 1) 0) +r-invalid-address+)
          (t (dotimes (i 32)
               (when (and (/= (aref *t-state* i) +t-free+) (/= (aref *t-state* i) +t-dead+))
                 (when (< written lim)
                   (wr32 (+ ptr (* written 4)) (aref *t-id* i))
                   (setq written (+ written 1)))
                 (setq total (+ total 1))))
             (setf (r 1) total)
             +ok+))))

(defun svc-terminate-process ()
  "TerminateProcess(R0 process)"
  (if (= (handle-of-kind (r 0) +o-process+) 0)
      +r-invalid-handle+
      (progn (cpu-stop 0) +ok+)))

(defun svc-kernel-set-state ()
  "KernelSetState(R0 type, R1 p0, R2 p1, R3 p2)"
  (let ((type (r 0)) (p0 (r 1)))
    (declare (type u32 type p0))
    (cond ((> type 10) +r-invalid-enum+)
          (t (when (= type 0) (setq *kernel-cpu-speed* (logand p0 3)))
             +ok+))))

;;; ---- user-to-user IPC ports and sessions ----------------------------------------------------------

(defun port-alloc ()
  (let ((r 0) (i 1))
    (declare (type u32 r i))
    (loop while (and (= r 0) (< i +max-ports+))
          do (when (= (aref *port-used* i) 0) (setq r i))
             (setq i (+ i 1)))
    r))

(defun usess-alloc ()
  (let ((r 0) (i 1))
    (declare (type u32 r i))
    (loop while (and (= r 0) (< i +max-usess+))
          do (when (= (aref *us-used* i) 0) (setq r i))
             (setq i (+ i 1)))
    r))

(defun port-name-eq-p (p addr len)
  (declare (type u32 p addr len))
  (if (/= (aref *port-name-len* p) len)
      nil
      (let ((ok t) (b (* p 12)))
        (declare (type u32 b))
        (dotimes (k len)
          (when (/= (aref *port-names* (+ b k)) (rd8 (+ addr k))) (setq ok nil)))
        ok)))

(defun port-find-name (addr)
  "find an active user-created named port matching guest C-string ADDR -> port slot, 0 if none"
  (declare (type u32 addr))
  (if (or (= addr 0) (not (ctr-range-mapped-p addr 1)))
      0
      (let ((len 0) (found 0))
        (declare (type u32 len found))
        (loop while (and (< len 12) (/= (rd8 (+ addr len)) 0)) do (setq len (+ len 1)))
        (when (and (> len 0) (<= len 11))
          (let ((p 1))
            (declare (type u32 p))
            (loop while (and (= found 0) (< p +max-ports+))
                  do (when (and (= (aref *port-used* p) 1)
                                (/= (aref *port-server-obj* p) 0)
                                (port-name-eq-p p addr len))
                       (setq found p))
                     (setq p (+ p 1)))))
        found)))

(defun usess-make-pair (port-slot)
  "allocate a user session slot + server/client session objects -> slot, 0 on OOM"
  (declare (type u32 port-slot))
  (let ((s (usess-alloc)))
    (declare (type u32 s))
    (if (= s 0)
        0
        (let ((so (obj-new +o-server-session+)) (co (obj-new +o-client-session+)))
          (declare (type u32 so co))
          (if (or (= so 0) (= co 0))
              (progn
                (unless (= so 0) (setf (okind so) +o-free+) (setq *objects-live* (- *objects-live* 1)))
                (unless (= co 0) (setf (okind co) +o-free+) (setq *objects-live* (- *objects-live* 1)))
                0)
              (progn
                (setf (oa so) s (oa co) s
                      (aref *us-used* s) 1
                      (aref *us-server-obj* s) so
                      (aref *us-client-obj* s) co
                      (aref *us-port* s) port-slot
                      (aref *us-active-client* s) 32
                      (aref *us-req-head* s) 0
                      (aref *us-req-count* s) 0)
                s))))))

(defun port-connect (p)
  "connect to user port P -> R1 client session handle, result"
  (declare (type u32 p))
  (cond ((or (= p 0) (= (aref *port-used* p) 0) (= (aref *port-server-obj* p) 0)) +r-session-closed+)
        ((or (>= (aref *port-active* p) (aref *port-max* p))
             (>= (aref *port-q-count* p) +port-q-cap+))
         +r-max-connections+)
        (t (let ((s (usess-make-pair p)))
             (declare (type u32 s))
             (if (= s 0)
                 +r-out-of-memory+
                 (let* ((so (aref *us-server-obj* s))
                        (co (aref *us-client-obj* s))
                        (hc (obj-handle co)))
                   (declare (type u32 so co hc))
                   (if (= hc 0)
                       (progn
                         (setf (okind so) +o-free+ (aref *us-used* s) 0
                               (aref *us-server-obj* s) 0 (aref *us-client-obj* s) 0)
                         (setq *objects-live* (- *objects-live* 1))
                         +r-out-of-handles+)
                       (let* ((head (aref *port-q-head* p))
                              (cnt (aref *port-q-count* p))
                              (tail (logand (+ head cnt) 15)))
                         (declare (type u32 head cnt tail))
                         (obj-ref so)
                         (setf (aref *port-q* (+ (* p +port-q-cap+) tail)) so
                               (aref *port-q-count* p) (+ cnt 1)
                               (aref *port-active* p) (+ (aref *port-active* p) 1))
                         (wake-waiters (aref *port-server-obj* p))
                         (setf (r 1) hc)
                         +ok+))))))))

(defun ipc-copy-message (from-tid to-tid)
  "copy and translate an IPC command buffer from FROM-TID's TLS+#x80 to TO-TID's TLS+#x80"
  (declare (type u32 from-tid to-tid))
  (let* ((src (+ (tls-of from-tid) #x80))
         (dst (+ (tls-of to-tid) #x80))
         (hdr (rd32 src))
         (norm (logand (ash hdr -6) #x3F))
         (xlat (logand hdr #x3F))
         (total (min 64 (+ 1 norm xlat)))
         (n-copy (min 64 (+ 1 norm)))
         (w (+ 1 norm)))
    (declare (type u32 src dst hdr norm xlat total n-copy w))
    (dotimes (k n-copy)
      (wr32 (+ dst (* 4 k)) (rd32 (+ src (* 4 k)))))
    (loop while (< w total)
          do (let ((d (rd32 (+ src (* 4 w)))))
               (declare (type u32 d))
               (wr32 (+ dst (* 4 w)) d)
               (cond
                 ((= (logand d #xF) 0)
                  (if (logbitp 5 d)
                      (progn
                        (when (< (+ w 1) total) (wr32 (+ dst (* 4 (+ w 1))) #x10))
                        (setq w (+ w 2)))
                      (let ((cnt (+ 1 (ash d -26))) (move-p (logbitp 4 d)))
                        (declare (type u32 cnt))
                        (dotimes (j cnt)
                          (when (< (+ w 1 j) total)
                            (let* ((h (rd32 (+ src (* 4 (+ w 1 j)))))
                                   (o (handle-obj h))
                                   (nh (if (= o 0) 0 (handle-new o))))
                              (declare (type u32 h o nh))
                              (when (and move-p (/= o 0)) (handle-close h))
                              (wr32 (+ dst (* 4 (+ w 1 j))) nh))))
                        (setq w (+ w 1 cnt)))))
                 ((= (logand d #xF) 2)
                  (let* ((sz (ash d -14))
                         (bid (logand (ash d -10) #xF))
                         (sptr (if (< (+ w 1) total) (rd32 (+ src (* 4 (+ w 1)))) 0))
                         (rd (rd32 (+ (tls-of to-tid) #x180 (* 8 bid))))
                         (rptr (rd32 (+ (tls-of to-tid) #x184 (* 8 bid)))))
                    (declare (type u32 sz bid sptr rd rptr))
                    (if (and (= (logand rd #xF) 2) (/= sptr 0) (/= rptr 0))
                        (let ((n (min sz (ash rd -14))))
                          (declare (type u32 n))
                          (dotimes (b n) (wr8 (+ rptr b) (rd8 (+ sptr b))))
                          (when (< (+ w 1) total) (wr32 (+ dst (* 4 (+ w 1))) rptr)))
                        (when (< (+ w 1) total) (wr32 (+ dst (* 4 (+ w 1))) sptr)))
                    (setq w (+ w 2))))
                 (t
                  (when (< (+ w 1) total) (wr32 (+ dst (* 4 (+ w 1))) (rd32 (+ src (* 4 (+ w 1))))))
                  (setq w (+ w 2)))))))
  nil)

(defun usess-send-sync (co)
  "SendSyncRequest on user ClientSession CO -> +R-SESSION-CLOSED+ or #xFFFFFFFF (blocked)"
  (declare (type u32 co))
  (let ((s (oa co)))
    (declare (type u32 s))
    (cond ((= (aref *us-server-obj* s) 0) +r-session-closed+)
          ((>= (aref *us-req-count* s) +usess-q-cap+) +r-out-of-memory+)
          (t (let* ((head (aref *us-req-head* s))
                    (cnt (aref *us-req-count* s))
                    (tail (logand (+ head cnt) 7)))
               (declare (type u32 head cnt tail))
               (setf (aref *us-req-q* (+ (* s +usess-q-cap+) tail)) *cur*
                     (aref *us-req-count* s) (+ cnt 1))
               (block-current +w-usess+ 0)
               (wake-waiters (aref *us-server-obj* s))
               #xFFFFFFFF)))))

(defun reply-recv-deliver (tid k)
  "deliver the signaled object at wait index K of thread TID -> result for R0"
  (declare (type u32 tid k))
  (let ((o (wobj tid k)))
    (declare (type u32 o))
    (if (= (okind o) +o-server-session+)
        (let ((s (oa o)))
          (declare (type u32 s))
          (if (> (aref *us-req-count* s) 0)
              (let* ((head (aref *us-req-head* s))
                     (ct (aref *us-req-q* (+ (* s +usess-q-cap+) head))))
                (declare (type u32 head ct))
                (setf (aref *us-req-head* s) (logand (+ head 1) 7)
                      (aref *us-req-count* s) (- (aref *us-req-count* s) 1)
                      (aref *us-active-client* s) ct)
                (ipc-copy-message ct tid)
                +ok+)
              +r-session-closed+))
        (progn (acquire o tid) +ok+))))

(defun reply-recv-wake (tid k)
  "wake server thread TID blocked in ReplyAndReceive on handle index K"
  (declare (type u32 tid k))
  (let ((res (reply-recv-deliver tid k)))
    (declare (type u32 res))
    (wake tid res k))
  nil)

(defun port-server-gone (o)
  (declare (type u32 o))
  (let ((p (oa o)))
    (declare (type u32 p))
    (setf (aref *port-server-obj* p) 0 (aref *port-name-len* p) 0)
    (loop while (> (aref *port-q-count* p) 0)
          do (let* ((head (aref *port-q-head* p))
                    (so (aref *port-q* (+ (* p +port-q-cap+) head))))
               (declare (type u32 head so))
               (setf (aref *port-q-head* p) (logand (+ head 1) 15)
                     (aref *port-q-count* p) (- (aref *port-q-count* p) 1))
               (obj-unref so)))
    (when (= (aref *port-client-obj* p) 0) (setf (aref *port-used* p) 0)))
  nil)

(defun port-client-gone (o)
  (declare (type u32 o))
  (let ((p (oa o)))
    (declare (type u32 p))
    (setf (aref *port-client-obj* p) 0)
    (when (= (aref *port-server-obj* p) 0) (setf (aref *port-used* p) 0)))
  nil)

(defun usess-server-gone (o)
  (declare (type u32 o))
  (let* ((s (oa o)) (ct (aref *us-active-client* s)))
    (declare (type u32 s ct))
    (setf (aref *us-server-obj* s) 0 (aref *us-active-client* s) 32)
    (when (and (< ct 32) (= (aref *t-state* ct) +t-waiting+) (= (aref *t-wait-kind* ct) +w-usess+))
      (wake ct +r-session-closed+ 0))
    (loop while (> (aref *us-req-count* s) 0)
          do (let* ((head (aref *us-req-head* s))
                    (qct (aref *us-req-q* (+ (* s +usess-q-cap+) head))))
               (declare (type u32 head qct))
               (setf (aref *us-req-head* s) (logand (+ head 1) 7)
                     (aref *us-req-count* s) (- (aref *us-req-count* s) 1))
               (when (and (< qct 32) (= (aref *t-state* qct) +t-waiting+) (= (aref *t-wait-kind* qct) +w-usess+))
                 (wake qct +r-session-closed+ 0))))
    (when (= (aref *us-client-obj* s) 0)
      (let ((p (aref *us-port* s)))
        (declare (type u32 p))
        (when (and (/= p 0) (> (aref *port-active* p) 0))
          (setf (aref *port-active* p) (- (aref *port-active* p) 1)))
        (setf (aref *us-port* s) 0 (aref *us-used* s) 0))))
  nil)

(defun usess-client-gone (o)
  (declare (type u32 o))
  (let* ((s (oa o)) (so (aref *us-server-obj* s)) (p (aref *us-port* s)))
    (declare (type u32 s so p))
    (setf (aref *us-client-obj* s) 0)
    (when (and (/= p 0) (> (aref *port-active* p) 0))
      (setf (aref *port-active* p) (- (aref *port-active* p) 1)))
    (setf (aref *us-port* s) 0)
    (if (/= so 0)
        (wake-waiters so)
        (setf (aref *us-used* s) 0)))
  nil)

(defun svc-create-port ()
  "CreatePort(R2 name, R3 max_sessions) -> R1 server_port, R2 client_port"
  (let ((name (r 2)) (max-s (r 3)) (len 0))
    (declare (type u32 name max-s len))
    (cond ((or (= max-s 0) (logbitp 31 max-s)) +r-out-of-range+)
          ((and (/= name 0) (not (ctr-range-mapped-p name 1))) +r-invalid-address+)
          (t
           (when (/= name 0)
             (loop while (and (< len 12) (/= (rd8 (+ name len)) 0)) do (setq len (+ len 1))))
           (cond ((> len 11) +r-out-of-range+)
                 ((and (> len 0) (/= (port-find-name name) 0)) +r-invalid-state+)
                 (t (let ((p (port-alloc)))
                      (declare (type u32 p))
                      (if (= p 0)
                          +r-out-of-memory+
                          (let ((so (obj-new +o-server-port+)) (co (obj-new +o-client-port+)))
                            (declare (type u32 so co))
                            (if (or (= so 0) (= co 0))
                                (progn
                                  (unless (= so 0) (setf (okind so) +o-free+) (setq *objects-live* (- *objects-live* 1)))
                                  (unless (= co 0) (setf (okind co) +o-free+) (setq *objects-live* (- *objects-live* 1)))
                                  +r-out-of-memory+)
                                (let ((hs (obj-handle so)) (hc (obj-handle co)))
                                  (declare (type u32 hs hc))
                                  (if (or (= hs 0) (= hc 0))
                                      (progn
                                        (unless (= hs 0) (handle-close hs))
                                        (unless (= hc 0) (handle-close hc))
                                        +r-out-of-handles+)
                                      (progn
                                        (setf (oa so) p (oa co) p
                                              (aref *port-used* p) 1
                                              (aref *port-server-obj* p) so
                                              (aref *port-client-obj* p) co
                                              (aref *port-max* p) max-s
                                              (aref *port-active* p) 0
                                              (aref *port-name-len* p) len
                                              (aref *port-q-head* p) 0
                                              (aref *port-q-count* p) 0)
                                        (dotimes (k len)
                                          (setf (aref *port-names* (+ (* p 12) k)) (rd8 (+ name k))))
                                        (setf (r 1) hs (r 2) hc)
                                        +ok+)))))))))))))

(defun svc-create-session-to-port ()
  "CreateSessionToPort(R1 client_port) -> R1 client_session"
  (let ((co (handle-of-kind (r 1) +o-client-port+)))
    (declare (type u32 co))
    (if (= co 0) +r-invalid-handle+ (port-connect (oa co)))))

(defun svc-create-session ()
  "CreateSession() -> R1 server_session, R2 client_session"
  (let ((s (usess-make-pair 0)))
    (declare (type u32 s))
    (if (= s 0)
        +r-out-of-memory+
        (let* ((so (aref *us-server-obj* s))
               (co (aref *us-client-obj* s))
               (hs (obj-handle so))
               (hc (obj-handle co)))
          (declare (type u32 so co hs hc))
          (if (or (= hs 0) (= hc 0))
              (progn
                (if (= hs 0)
                    (progn (setf (okind so) +o-free+) (setq *objects-live* (- *objects-live* 1)))
                    (handle-close hs))
                (if (= hc 0)
                    (progn (setf (okind co) +o-free+) (setq *objects-live* (- *objects-live* 1)))
                    (handle-close hc))
                (setf (aref *us-used* s) 0 (aref *us-server-obj* s) 0 (aref *us-client-obj* s) 0)
                +r-out-of-handles+)
              (progn (setf (r 1) hs (r 2) hc) +ok+))))))

(defun svc-accept-session ()
  "AcceptSession(R1 server_port) -> R1 server_session"
  (let ((po (handle-of-kind (r 1) +o-server-port+)))
    (declare (type u32 po))
    (if (= po 0)
        +r-invalid-handle+
        (let ((p (oa po)))
          (declare (type u32 p))
          (if (= (aref *port-q-count* p) 0)
              +r-not-found+
              (let* ((head (aref *port-q-head* p))
                     (so (aref *port-q* (+ (* p +port-q-cap+) head)))
                     (hs (handle-new so)))
                (declare (type u32 head so hs))
                (setf (aref *port-q-head* p) (logand (+ head 1) 15)
                      (aref *port-q-count* p) (- (aref *port-q-count* p) 1))
                (obj-unref so)
                (if (= hs 0) +r-out-of-handles+ (progn (setf (r 1) hs) +ok+))))))))

(defun svc-reply-and-receive ()
  "ReplyAndReceive(R1 handles, R2 count, R3 reply_target) -> R0 result, R1 index"
  (let ((harr (r 1)) (n (r 2)) (reply-h (r 3)) (bad 0) (reply-closed 0))
    (declare (type u32 harr n reply-h bad reply-closed))
    (cond ((or (> n +max-wait+) (logbitp 31 n))
           (setf (r 1) #xFFFFFFFF) +r-out-of-range+)
          ((and (> n 0) (not (ctr-range-mapped-p harr (* n 4))))
           (setf (r 1) #xFFFFFFFF) +r-invalid-address+)
          (t
           (dotimes (k n)
             (let ((o (handle-obj (rd32 (+ harr (* 4 k))))))
               (declare (type u32 o))
               (if (= o 0) (setq bad 1) (setf (aref *t-wobj* (+ (* *cur* +max-wait+) k)) o))))
           (if (= bad 1)
               (progn (setf (r 1) #xFFFFFFFF) +r-invalid-handle+)
               (let ((reply-ok 1))
                 (declare (type u32 reply-ok))
                 (when (/= reply-h 0)
                   (let ((ro (handle-of-kind reply-h +o-server-session+)))
                     (declare (type u32 ro))
                     (if (= ro 0)
                         (setq reply-ok 0)
                         (let* ((rs (oa ro)) (ct (aref *us-active-client* rs)))
                           (declare (type u32 rs ct))
                           (if (< ct 32)
                               (progn
                                 (setf (aref *us-active-client* rs) 32)
                                 (if (and (/= (aref *us-client-obj* rs) 0)
                                          (= (aref *t-state* ct) +t-waiting+)
                                          (= (aref *t-wait-kind* ct) +w-usess+))
                                     (progn (ipc-copy-message *cur* ct) (wake ct +ok+ 0))
                                     (setq reply-closed 1)))
                               (when (= (aref *us-client-obj* rs) 0) (setq reply-closed 1)))))))
                 (cond ((= reply-ok 0) (setf (r 1) #xFFFFFFFF) +r-invalid-handle+)
                       ((= n 0) (setf (r 1) #xFFFFFFFF) (if (= reply-closed 1) +r-session-closed+ +ok+))
                       (t (setf (aref *t-wait-n* *cur*) n (aref *t-wait-all* *cur*) 0)
                          (let ((k (wait-ready-index *cur*)))
                            (declare (type u32 k))
                            (if (/= k #xFFFFFFFF)
                                (let ((res (reply-recv-deliver *cur* k)))
                                  (declare (type u32 res))
                                  (setf (r 1) k)
                                  res)
                                (progn (block-current +w-reply-recv+ 0) #xFFFFFFFF)))))))))))

(defun svc-unknown (n)
  (declare (type u32 n))
  (setq *svc-unknown* (+ *svc-unknown* 1))
  (when (first-time-p (+ #x20000000 n))
    (say 0 "ctr: SVC " (hex n 2) " is not described yet: answered " (hex +r-not-implemented+ 8) " (once)"))
  +r-not-implemented+)

;;; ---- declarative :aapcs32 SVC hooks and dispatch (src/core/hook.lisp) -----------------------------

(defconstant +ctr-svc-entry+ #x00000008)

(define-swi-hook-macro defctr-svc
  :abi :aapcs32
  :at +ctr-svc-entry+
  :selector :imm
  :selector-mask #xFF
  :prefix "CTR/SVC-"
  :package :sys.ctr.hle
  :outcomes (:go :blocked :ended)
  :cpu-sym nil
  :arg-type u32
  :return-value t
  :reg-form (lambda (idx) `(r ,idx))
  :stack-form (lambda (off) `(mem-read 32 (wrap 32 (+ (r 13) ,off)) :le)))

(defctr-svc #x01 "svc::ControlMemory" :ret :u32 :args () :clobbers ("R0" "R1") (svc-control-memory))
(defctr-svc #x02 "svc::QueryMemory" :ret :u32 :args () :clobbers ("R0" "R1" "R2" "R3" "R4" "R5") (svc-query-memory))
(defctr-svc #x03 "svc::ExitProcess" :ret :u32 :args () :outcomes (:ended)
  (say 1 "ctr: the program exited") (cpu-stop 0) +ok+)
(defctr-svc #x04 "svc::GetProcessAffinityMask" :ret :u32 :args () (svc-get-process-affinity-mask))
(defctr-svc #x05 "svc::SetProcessAffinityMask" :ret :u32 :args () (svc-set-process-affinity-mask))
(defctr-svc #x06 "svc::GetProcessIdealProcessor" :ret :u32 :args () :clobbers ("R0" "R1") (svc-get-process-ideal-processor))
(defctr-svc #x07 "svc::SetProcessIdealProcessor" :ret :u32 :args () (svc-set-process-ideal-processor))
(defctr-svc #x08 "svc::CreateThread" :ret :u32 :args () :clobbers ("R0" "R1") (svc-create-thread))
(defctr-svc #x09 "svc::ExitThread" :ret :void :args () :outcomes (:ended)
  (thread-exit *cur*) #xFFFFFFFF)
(defctr-svc #x0A "svc::SleepThread" :ret :u32 :args () :outcomes (:blocked) (svc-sleep-thread))
(defctr-svc #x0B "svc::GetThreadPriority" :ret :u32 :args () :clobbers ("R0" "R1") (svc-get-thread-priority))
(defctr-svc #x0C "svc::SetThreadPriority" :ret :u32 :args () (svc-set-thread-priority))
(defctr-svc #x0D "svc::GetThreadAffinityMask" :ret :u32 :args () (svc-get-thread-affinity-mask))
(defctr-svc #x0E "svc::SetThreadAffinityMask" :ret :u32 :args () (svc-set-thread-affinity-mask))
(defctr-svc #x0F "svc::GetThreadIdealProcessor" :ret :u32 :args () :clobbers ("R0" "R1") (svc-get-thread-ideal-processor))
(defctr-svc #x10 "svc::SetThreadIdealProcessor" :ret :u32 :args () (svc-set-thread-ideal-processor))
(defctr-svc #x11 "svc::GetCurrentProcessorNumber" :ret :u32 :args () (aref *t-ideal-cpu* *cur*))
(defctr-svc #x13 "svc::CreateMutex" :ret :u32 :args () :clobbers ("R0" "R1") (svc-create-mutex))
(defctr-svc #x14 "svc::ReleaseMutex" :ret :u32 :args () (svc-release-mutex))
(defctr-svc #x15 "svc::CreateSemaphore" :ret :u32 :args () :clobbers ("R0" "R1") (svc-create-semaphore))
(defctr-svc #x16 "svc::ReleaseSemaphore" :ret :u32 :args () :clobbers ("R0" "R1") (svc-release-semaphore))
(defctr-svc #x17 "svc::CreateEvent" :ret :u32 :args () :clobbers ("R0" "R1") (svc-create-event +o-event+))
(defctr-svc #x18 "svc::SignalEvent" :ret :u32 :args () (svc-signal-event))
(defctr-svc #x19 "svc::ClearEvent" :ret :u32 :args () (svc-clear +o-event+))
(defctr-svc #x1A "svc::CreateTimer" :ret :u32 :args () :clobbers ("R0" "R1") (svc-create-event +o-timer+))
(defctr-svc #x1B "svc::SetTimer" :ret :u32 :args () (svc-set-timer))
(defctr-svc #x1C "svc::CancelTimer" :ret :u32 :args () (svc-cancel-timer))
(defctr-svc #x1D "svc::ClearTimer" :ret :u32 :args () (svc-clear +o-timer+))
(defctr-svc #x1E "svc::CreateMemoryBlock" :ret :u32 :args () :clobbers ("R0" "R1") (svc-create-memory-block))
(defctr-svc #x1F "svc::MapMemoryBlock" :ret :u32 :args () (svc-map-memory-block))
(defctr-svc #x20 "svc::UnmapMemoryBlock" :ret :u32 :args () (svc-unmap-memory-block))
(defctr-svc #x21 "svc::CreateAddressArbiter" :ret :u32 :args () :clobbers ("R0" "R1") (made (obj-new +o-arbiter+)))
(defctr-svc #x22 "svc::ArbitrateAddress" :ret :u32 :args () :outcomes (:blocked) (svc-arbitrate-address))
(defctr-svc #x23 "svc::CloseHandle" :ret :u32 :args ((hdl :u32)) (handle-close hdl))
(defctr-svc #x24 "svc::WaitSynchronization1" :ret :u32 :args () :outcomes (:blocked) (svc-wait1))
(defctr-svc #x25 "svc::WaitSynchronizationN" :ret :u32 :args () :clobbers ("R0" "R1") :outcomes (:blocked) (svc-wait-n))
(defctr-svc #x26 "svc::CancelSynchronization" :ret :u32 :args () (svc-cancel-synchronization))
(defctr-svc #x27 "svc::DuplicateHandle" :ret :u32 :args () :clobbers ("R0" "R1") (svc-duplicate-handle))
(defctr-svc #x28 "svc::GetSystemTick" :ret :u64 :args () (put-u64 0 *ticks*) #xFFFFFFFF)
(defctr-svc #x29 "svc::GetHandleInfo" :ret :u32 :args () :clobbers ("R0" "R1" "R2") (svc-get-handle-info))
(defctr-svc #x2A "svc::GetSystemInfo" :ret :u32 :args () :clobbers ("R0" "R1" "R2") (svc-get-system-info))
(defctr-svc #x2B "svc::GetProcessInfo" :ret :u32 :args () :clobbers ("R0" "R1" "R2") (svc-get-process-info))
(defctr-svc #x2C "svc::GetThreadInfo" :ret :u32 :args () :clobbers ("R0" "R1" "R2") (svc-get-thread-info))
(defctr-svc #x2D "svc::ConnectToPort" :ret :u32 :args () :clobbers ("R0" "R1") (svc-connect-to-port))
(defctr-svc #x32 "svc::SendSyncRequest" :ret :u32 :args ((hdl :u32)) :outcomes (:blocked) (ipc-request hdl))
(defctr-svc #x33 "svc::OpenProcess" :ret :u32 :args () :clobbers ("R0" "R1") (svc-open-process))
(defctr-svc #x34 "svc::OpenThread" :ret :u32 :args () :clobbers ("R0" "R1") (svc-open-thread))
;; GetProcessId of a process, GetProcessIdOfThread of a thread: the application's id, 0 with a refusal [AZAHAR]
(defctr-svc #x35 "svc::GetProcessId" :ret :u32 :args ((out :u32) (proc :u32)) :clobbers ("R0" "R1")
  (let ((ok (/= (handle-of-kind proc +o-process+) 0)))
    (setf (r 1) (if ok #x10 0)) (if ok +ok+ +r-invalid-handle+)))
(defctr-svc #x36 "svc::GetProcessIdOfThread" :ret :u32 :args ((out :u32) (thr :u32)) :clobbers ("R0" "R1")
  (let ((ok (/= (thread-of-handle thr) 32)))
    (setf (r 1) (if ok #x10 0)) (if ok +ok+ +r-invalid-handle+)))
(defctr-svc #x37 "svc::GetThreadId" :ret :u32 :args ((out :u32) (thr :u32)) :clobbers ("R0" "R1")
  (let ((i (thread-of-handle thr)))
    (if (= i 32) +r-invalid-handle+ (progn (setf (r 1) (aref *t-id* i)) +ok+))))
;; GetResourceLimit(R1 process) -> R1 a handle of its limit
(defctr-svc #x38 "svc::GetResourceLimit" :ret :u32 :args ((out :u32) (proc :u32)) :clobbers ("R0" "R1")
  (if (= (handle-of-kind proc +o-process+) 0)
      (progn (setf (r 1) 0) +r-invalid-handle+)
      (let ((h (handle-new *limit-obj*))) (setf (r 1) h) (if (= h 0) +r-out-of-handles+ +ok+))))
(defctr-svc #x39 "svc::GetResourceLimitLimitValues" :ret :u32 :args () (svc-limit-values 0))
(defctr-svc #x3A "svc::GetResourceLimitCurrentValues" :ret :u32 :args () (svc-limit-values 1))
(defctr-svc #x3B "svc::GetThreadContext" :ret :u32 :args () (svc-get-thread-context))
(defctr-svc #x3C "svc::Break" :ret :u32 :args () :outcomes (:ended) (svc-break))
(defctr-svc #x3D "svc::OutputDebugString" :ret :u32 :args () (svc-output-debug-string))
(defctr-svc #x47 "svc::CreatePort" :ret :u32 :args () :clobbers ("R0" "R1" "R2") (svc-create-port))
(defctr-svc #x48 "svc::CreateSessionToPort" :ret :u32 :args () :clobbers ("R0" "R1") (svc-create-session-to-port))
(defctr-svc #x49 "svc::CreateSession" :ret :u32 :args () :clobbers ("R0" "R1" "R2") (svc-create-session))
(defctr-svc #x4A "svc::AcceptSession" :ret :u32 :args () :clobbers ("R0" "R1") (svc-accept-session))
(defctr-svc #x4F "svc::ReplyAndReceive" :ret :u32 :args () :clobbers ("R0" "R1") :outcomes (:blocked) (svc-reply-and-receive))
;; a process's data caches (InvalidateProcessDataCache, StoreProcessDataCache, FlushProcessDataCache:
;; process R0, address R1, size R2): the host's memory is coherent, the process is checked [AZAHAR]
(defctr-svc (#x52 #x53 #x54) "svc::FlushProcessDataCache" :ret :u32
  :args ((proc :u32) (addr :addr) (size :u32))
  (if (= (handle-of-kind proc +o-process+) 0) +r-invalid-handle+ +ok+))
(defctr-svc #x65 "svc::GetProcessList" :ret :u32 :args () :clobbers ("R0" "R1") (svc-get-process-list))
(defctr-svc #x66 "svc::GetThreadList" :ret :u32 :args () :clobbers ("R0" "R1") (svc-get-thread-list))
(defctr-svc #x70 "svc::ControlProcessMemory" :ret :u32 :args () (svc-control-process-memory))
(defctr-svc #x76 "svc::TerminateProcess" :ret :u32 :args () :outcomes (:ended) (svc-terminate-process))
(defctr-svc #x78 "svc::CreateResourceLimit" :ret :u32 :args () :clobbers ("R0" "R1") (made (obj-new +o-limit+)))
(defctr-svc #x7C "svc::KernelSetState" :ret :u32 :args () (svc-kernel-set-state))
(defctr-svc #x7D "svc::QueryProcessMemory" :ret :u32 :args () :clobbers ("R0" "R1" "R2" "R3" "R4" "R5") (svc-query-process-memory))
;; Luma3DS's InvalidateInstructionCacheRange and InvalidateEntireInstructionCache: code written since its
;; translation must run as written, so a build that keeps translated code drops it
(defctr-svc (#x93 #x94) "svc::InvalidateInstructionCache" :ret :u32 :args ()
  (cpu-code-changed) +ok+)

(define-swi-dispatch svc-call
  :abi :aapcs32
  :at +ctr-svc-entry+
  :mask #xFF
  :cpu-sym nil
  :num-sym n
  :return-value t
  :doc "SVC N -> the result for R0, or #xFFFFFFFF when R0 is the SVC's own (or the thread is gone)"
  :otherwise ((svc-unknown n)))

(defun ctr-svc (cpu n)
  (declare (type arm cpu) (type u32 n) (ignorable cpu))
  (let ((res (svc-call n)))
    (declare (type u32 res))
    (unless (= res #xFFFFFFFF) (set-r *cur* 0 res)))
  (unless (= *cpu-stopped* 1)
    (schedule)
    (next-event))
  nil)

;;; ---- the process ----------------------------------------------------------------------------------

(defun hle-boot ()
  "the application's process: its objects, its main thread (the CPU's state at the entry, which
   ctr-start set), the services"
  (handles-reset)
  (threads-reset)
  (services-reset)                              ; ipc.lisp
  (let ((i (thread-new *main-prio* (arm-pc *cpu*) 0 (aref (arm-r *cpu*) 13))))
    (setq *cur* i *cur-live* 0)
    (schedule))
  (next-event)
  nil)
