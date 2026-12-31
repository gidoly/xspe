;;;; thread.lisp - Horizon's threads on the thread machinery: handles, the policy, the thread SVCs.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A thread is a slot of the machinery's table (src/core/sched/table.lisp): its
;;;; state, priority (0 the highest, 63 the lowest), core and core mask and
;;;; the record of a wait. The kernel keeps beside it its A64 registers
;;;; (*K-CPU*), entry, argument, stack, TLS, ideal core and handle. A handle
;;;; is (serial << 15) | index into the handle table, its serial never 0;
;;;; 0xFFFF8000 is the calling thread's pseudo-handle. A handle names a
;;;; thread, an IPC session, an event (event.lisp) or a shared memory
;;;; (shmem.lisp): its kind. The IPC area (src/os/horizon/ipc)
;;;; frees a session when its handle closes (handle-closed). A thread that exits
;;;; is a zombie while a handle names it: its handle is signaled, which
;;;; WaitSynchronization sees (sync.lisp); CloseHandle then frees its slot.
;;;;
;;;; The policy the machinery calls (src/core/sched/hooks.lisp):
;;;;
;;;;   * os-pick: the four cores in turn, and for a core the ready thread of
;;;;     highest priority whose core mask has the core, the least recently
;;;;     run among equals (the deterministic mode; in the host mode the
;;;;     host's scheduler runs every ready thread).
;;;;   * os-call: an SVC. The interpreter stops on it with the pc on the SVC
;;;;     (src/isa/a64/ldst.lisp); the kernel reads the number, steps past it
;;;;     and runs its handler (dispatch.lisp).
;;;;   * os-set-result: a wait's result in W0 (not for a sleep: SleepThread
;;;;     returns nothing); os-timeout: TimedOut (0xEA01) for each kind, but
;;;;     a parked request, which comes again marked late (request-park).
;;;;
;;;; Facts: Switchbrew "SVC" and "Error codes" (module 1, the kernel:
;;;; description << 9 | 1); ScarletNX's svc.c and sync.c, which port Eden's
;;;; kernel ([SCARLETNX], [EDEN]): the checks and their order, the default
;;;; core and priority mask before an NPDM says (cores 0-3, priorities
;;;; 4-63).

(in-package :os.horizon.kernel)

;;; ---- results -------------------------------------------------------------------------------

(defconstant rc-ok 0)
(defconstant rc-invalid-size #xCA01)           ; 101
(defconstant rc-invalid-address #xCC01)        ; 102
(defconstant rc-out-of-resource #xCE01)        ; 103
(defconstant rc-out-of-handles #xD201)         ; 105
(defconstant rc-invalid-current-memory #xD401) ; 106
(defconstant rc-invalid-new-memory-permission #xD801) ; 108
(defconstant rc-invalid-priority #xE001)       ; 112
(defconstant rc-invalid-core-id #xE201)        ; 113
(defconstant rc-invalid-handle #xE401)         ; 114
(defconstant rc-invalid-pointer #xE601)        ; 115
(defconstant rc-invalid-combination #xE801)    ; 116
(defconstant rc-timed-out #xEA01)              ; 117
(defconstant rc-cancelled #xEC01)              ; 118
(defconstant rc-out-of-range #xEE01)           ; 119
(defconstant rc-invalid-enum-value #xF001)     ; 120
(defconstant rc-not-found #xF201)              ; 121
(defconstant rc-busy #xF401)                   ; 122
(defconstant rc-session-closed #xF601)         ; 123
(defconstant rc-not-handled #xF801)            ; 124: a program's answer to an exception that it leaves to the kernel
(defconstant rc-invalid-state #xFA01)          ; 125
(defconstant rc-thread-limit-reached #x10801)  ; 132 (LimitReached)
(defconstant rc-message-too-large #x20801)     ; 260

;;; ---- the process's limits ------------------------------------------------------------------

(defconstant +thread-limit+ 96)                ; Switch 1 application thread limit ([SCARLETNX] kernel_int.h, THREAD_MAX)

(defconstant +pseudo-thread+ #xFFFF8000)       ; the calling thread
(defconstant +tls-size+ #x200)                 ; a thread's TLS block (Switchbrew "Thread Local Storage")
;; HOS 22.0.0+: the thread's own handle in its TLS at 0x110 ([SCARLETNX] src/nx/hle/kernel/thread.c,
;; kthread_set_own_handle): InternalCriticalSection::IsLockedByCurrentThread compares against it, so leaving it
;; 0 matches every unlocked mutex word
(defconstant +tls-own-handle+ #x110)
;; HOS 14.0.0+: cache-maintenance-in-progress byte at TLS + 0x104 ([SWITCHBREW] "Thread Local Storage",
;; libnx source/arm/cache.s): userland sets it around dc/ic loops so the kernel issues dsb sy on migration
(defconstant +tls-cache-flag+ #x104)

(defun prio-ok (prio)
  (declare (type (signed-byte 32) prio))
  (and (>= prio 0) (< prio 64) (logbitp prio *npdm-prio-mask*)))

;; a nanosecond timeout as the machinery's microseconds: 0 (no deadline)
;; for a negative one, at least 1 for a positive one
(defun ns-usec (ns)
  "the machinery's microseconds for a nanosecond timeout: 0 (no deadline) for a negative one or one the
   SDK makes of UINT32_MAX milliseconds (its infinity, 4294967295000000 ns), at least 1 for a positive one"
  (declare (type (signed-byte 64) ns))
  (if (or (<= ns 0) (>= ns 4000000000000000)) 0 (floor (+ ns 999) 1000)))

;;; ---- the kernel's arrays by slot -------------------------------------------------------------

;; what a waiting thread waits for (the machinery's *THR-WAIT*) and on what (*THR-WOBJ*)
(defconstant wait-sleep 1)       ; SleepThread: the deadline
(defconstant wait-lock 2)        ; a mutex word WOBJ to be handed to it; WARG1 its tag
(defconstant wait-cv 3)          ; a condition variable's key WOBJ; WARG0 the mutex, WARG1 the tag
(defconstant wait-addr 4)        ; WaitForAddress on the word WOBJ
(defconstant wait-sync 5)        ; WaitSynchronization: WARG0 the handles, WARG1 how many
(defconstant wait-request 6)     ; an IPC request parked (request-park): WOBJ a word of its service's
(defconstant wait-pause 7)       ; paused by SetThreadActivity at its SVC (host mode): the pc on the SVC, which runs
                                 ; when the thread resumes
(defconstant wait-settle 8)      ; SetThreadActivity or GetThreadContext3 until thread WOBJ pauses (host mode): WARG0
                                 ; 1 for GetThreadContext3, WARG1 its context's address
(defconstant wait-ipc 9)         ; SendSyncRequest on a local client session: waiting for server reply
(defconstant wait-reply 10)      ; ReplyAndReceive: WARG0 the handles, WARG1 how many

(defconstant +wait-handles-max+ 64)
(declaim (type (simple-array a64 (256)) *k-cpu*)
         (type (simple-array (unsigned-byte 64) (256)) *k-entry* *k-arg* *k-stack* *k-tls* *k-id*)
         (type (simple-array (unsigned-byte 64) (256)) *k-stack-lo* *k-stack-size* *k-stack-vm-gen*)
         (type (simple-array (unsigned-byte 64) (256)) *k-reply-buf* *k-reply-size* *k-wait-seq* *k-exc-ctx* *k-svc-pc*)
         (type (simple-array (unsigned-byte 64) (5376)) *k-exc-regs*)
         (type (unsigned-byte 64) *k-next-id*)
         (type (simple-array (unsigned-byte 32) (256)) *k-handle*)
         (type (simple-array (signed-byte 32) (256)) *k-ideal* *k-base-prio*)
         (type (simple-array (unsigned-byte 32) (256)) *k-lock-owner*)
         (type (simple-array (unsigned-byte 32) (16384)) *k-wait-objs*)
         (type (simple-array (unsigned-byte 8) (256)) *k-closed* *k-main* *k-cancel*)
         (type (simple-array (unsigned-byte 8) (256)) *k-late* *k-suspended* *k-in-exc*)
         (type (unsigned-byte 8) *k-exit* *k-turn* *k-parked* *k-todo* *k-hbl* *k-svc-switched*)
         (type (unsigned-byte 64) *k-return*) (type (unsigned-byte 32) *k-loader-handles*))
(defparameter *k-cpu* (let ((v (make-array 256))) (dotimes (i 256 v) (setf (aref v i) (make-a64)))))
(defparameter *k-entry* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *k-stack-lo* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *k-stack-size* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *k-stack-vm-gen* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *k-arg* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *k-stack* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *k-tls* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *k-reply-buf* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *k-reply-size* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *k-handle* (make-array 256 :element-type '(unsigned-byte 32) :initial-element 0))
;; a thread's id (GetThreadId): the process's threads count from 0x50, the main thread first, as ScarletNX's
;; kernel numbers them (hle.c, thread.c); an id is not used again
(defparameter *k-id* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *k-next-id* #x50)
(defparameter *k-ideal* (make-array 256 :element-type '(signed-byte 32) :initial-element 0))
;; the priority a thread has of its own (CreateThread's, SetThreadPriority's); the machinery's *THR-PRIO* is the one
;; it runs at, raised by the threads that wait for its mutexes (sync.lisp, prio-restore)
(defparameter *k-base-prio* (make-array 256 :element-type '(signed-byte 32) :initial-element 0))
;; the owner of the mutex a thread waits for (wait-lock), or THREAD-MAX
(defparameter *k-lock-owner* (make-array 256 :element-type '(unsigned-byte 32) :initial-element thread-max))
;; snapshotted waitable objects for wait-sync / wait-reply (64 per thread slot)
(defparameter *k-wait-objs* (make-array 16384 :element-type '(unsigned-byte 32) :initial-element #xFFFFFFFF))
(defparameter *k-wait-seq* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *k-closed* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *k-main* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *k-cancel* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)) ; 1: a CancelSynchronization waits for the next wait
(defparameter *k-exit* 0)        ; 1: the process asked to end (ExitProcess)
(defparameter *k-hbl* 0)         ; 1: standalone NRO boot passes HBL LoaderConfig (X1 = -1)
(defparameter *k-return* 0)      ; with *k-hbl*: X30, where the loader goes on when the program returns, an ExitProcess
(defparameter *k-loader-handles* 0) ; the handles open when the loader starts the program: its own
(defparameter *k-turn* 0)        ; the core the next pick looks at first
(defparameter *k-late* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0)) ; 1: its parked request is late
(defparameter *k-in-exc* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *k-exc-ctx* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *k-exc-regs* (make-array 5376 :element-type '(unsigned-byte 64) :initial-element 0)) ; 256 * 21 (x9..x29)
(defparameter *k-svc-pc* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *k-svc-switched* 0) ; 1: HLE IPC served the current SVC (where the console's server thread ran)

;;; ---- AArch32 per-thread CPU helpers (present when ISA.A32 + :a32-wide are in the build) ------

(defmacro define-horizon-a32-helpers ()
  (if (horizon-has-a32-p)
      (let ((arm-t (a32sym "ARM"))
            (make-arm (a32sym "MAKE-ARM"))
            (arm-r (a32sym "ARM-R"))
            (arm-d (a32sym "ARM-D"))
            (arm-cpsr (a32sym "ARM-CPSR"))
            (arm-pc (a32sym "ARM-PC"))
            (arm-npc (a32sym "ARM-NPC"))
            (arm-exc (a32sym "ARM-EXC"))
            (arm-fpscr (a32sym "ARM-FPSCR"))
            (arm-tpidrurw (a32sym "ARM-TPIDRURW"))
            (arm-tpidruro (a32sym "ARM-TPIDRURO"))
            (arm-excl-on (a32sym "ARM-EXCL-ON"))
            (arm-run (a32sym "ARM-RUN"))
            (it-advance (a32sym "IT-ADVANCE"))
            (a32-counter (a32sym "A32-COUNTER"))
            (a32-exc-syscall (a32sym "+EXC-SYSCALL+"))
            (a32-exc-illegal (a32sym "+EXC-ILLEGAL+")))
        `(progn
           (declaim (type (simple-array ,arm-t (256)) *k-arm*))
           (defparameter *k-arm* (let ((v (make-array 256))) (dotimes (i 256 v) (setf (aref v i) (,make-arm)))))

           (defun proc32-p () (= *npdm-is64* 0))

           (defun k-reg (slot i)
             (declare (type (unsigned-byte 32) slot i))
             (if (= *npdm-is64* 0)
                 (wrap 64 (aref (,arm-r (aref *k-arm* slot)) i))
                 (aref (a64-x (aref *k-cpu* slot)) i)))

           (defun k-set-reg (slot i v)
             (declare (type (unsigned-byte 32) slot i) (type (unsigned-byte 64) v))
             (if (= *npdm-is64* 0)
                 (setf (aref (,arm-r (aref *k-arm* slot)) i) (wrap 32 v))
                 (setf (aref (a64-x (aref *k-cpu* slot)) i) v))
             nil)

           (defun k-pc (slot)
             (declare (type (unsigned-byte 32) slot))
             (if (= *npdm-is64* 0)
                 (wrap 64 (,arm-pc (aref *k-arm* slot)))
                 (a64-pc (aref *k-cpu* slot))))

           (defun k-lr (slot)
             (declare (type (unsigned-byte 32) slot))
             (if (= *npdm-is64* 0)
                 (wrap 64 (aref (,arm-r (aref *k-arm* slot)) 14))
                 (aref (a64-x (aref *k-cpu* slot)) 30)))

           (defun k-sp (slot)
             (declare (type (unsigned-byte 32) slot))
             (if (= *npdm-is64* 0)
                 (wrap 64 (aref (,arm-r (aref *k-arm* slot)) 13))
                 (aref (a64-x (aref *k-cpu* slot)) 31)))

           (defun k-exc (slot)
             (declare (type (unsigned-byte 32) slot))
             (if (= *npdm-is64* 0)
                 (,arm-exc (aref *k-arm* slot))
                 (a64-exc (aref *k-cpu* slot))))

           (defun k-arm-setup (slot)
             (declare (type (unsigned-byte 32) slot))
             (let* ((arm (aref *k-arm* slot))
                    (entry (wrap 32 (aref *k-entry* slot)))
                    (thumb (logand entry 1))
                    (pc (logand entry (if (= thumb 1) #xFFFFFFFE #xFFFFFFFC))))
               (declare (type ,arm-t arm) (type (unsigned-byte 32) entry thumb pc))
               (dotimes (i 16) (setf (aref (,arm-r arm) i) 0))
               (dotimes (i 32) (setf (aref (,arm-d arm) i) 0))
               (setf (aref (,arm-r arm) 0) (wrap 32 (aref *k-arg* slot))
                     (aref (,arm-r arm) 13) (wrap 32 (aref *k-stack* slot))
                     (,arm-pc arm) pc (,arm-npc arm) pc
                     (,arm-cpsr arm) (if (= thumb 1) #x30 #x10)
                     (,arm-fpscr arm) 0 (,arm-exc arm) 0 (,arm-excl-on arm) 0
                     (,arm-tpidrurw arm) 0 (,arm-tpidruro arm) (wrap 32 (aref *k-tls* slot)))
               (when (= (aref *k-main* slot) 1)
                 (setf (aref (,arm-r arm) 1) (if (= *k-hbl* 1) #xFFFFFFFF (aref *k-handle* slot))))
               nil))

           ;; a thread's A32 code, as OS-RUN its A64's: the interpreter here, blocks where a recompiler of A32
           ;; defines it again (src/sys/nx/a32rec.lisp)
           (declaim (notinline os-run-arm))
           (defun os-run-arm (arm max)
             (declare (type ,arm-t arm) (type (unsigned-byte 32) max))
             (,arm-run arm 0 max))

           (defun k-arm-step (slot max)
             (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) max))
             (let* ((arm (aref *k-arm* slot))
                    (n (os-run-arm arm (min max #xFFFFFFFF))))
               (declare (type ,arm-t arm) (type (unsigned-byte 32) n))
               (when (and (= n 0) (= (,arm-exc arm) 0))
                 (setf (,arm-exc arm) ,a32-exc-illegal))
               (wrap 64 n)))

           (defun k-arm-call-p (slot)
             (declare (type (unsigned-byte 32) slot))
             (= (,arm-exc (aref *k-arm* slot)) ,a32-exc-syscall))

           (defun k-arm-fault-p (slot)
             (declare (type (unsigned-byte 32) slot))
             (let ((e (,arm-exc (aref *k-arm* slot))))
               (and (/= e 0) (/= e ,a32-exc-syscall))))

           (defun k-arm-clear-exc (slot)
             (declare (type (unsigned-byte 32) slot))
             (setf (,arm-exc (aref *k-arm* slot)) 0)
             nil)

           (defun k-arm-svc-enter (slot)
             (declare (type (unsigned-byte 32) slot))
             (let* ((arm (aref *k-arm* slot))
                    (pc (,arm-pc arm))
                    (cpsr (,arm-cpsr arm))
                    (thumb (logbitp 5 cpsr))
                    (n (if thumb (wr8 (wrap 64 pc)) (logand (wr32 (wrap 64 pc)) #xFFFFFF)))
                    (next-pc (wrap 32 (+ pc (if thumb 2 4)))))
               (declare (type ,arm-t arm) (type (unsigned-byte 32) pc cpsr n next-pc))
               (setf (aref *k-svc-pc* slot) (wrap 64 pc)
                     (,arm-exc arm) 0
                     (,arm-pc arm) next-pc
                     (,arm-npc arm) next-pc)
               n))

           (defun k-arm-svc-finish (slot)
             (declare (type (unsigned-byte 32) slot))
             (let* ((arm (aref *k-arm* slot))
                    (cpsr (,arm-cpsr arm)))
               (declare (type ,arm-t arm) (type (unsigned-byte 32) cpsr))
               (when (logbitp 5 cpsr)
                 (let ((it (logior (ash (ldb (byte 6 10) cpsr) 2) (ldb (byte 2 25) cpsr))))
                   (declare (type (unsigned-byte 8) it))
                   (when (/= (logand it 15) 0)
                     (let ((nit (,it-advance it)))
                       (declare (type (unsigned-byte 8) nit))
                       (setf (,arm-cpsr arm)
                             (logior (logand cpsr #xF9FF03FF)
                                     (ash (ldb (byte 6 2) nit) 10)
                                     (ash (ldb (byte 2 0) nit) 25))))))))
             nil)

           (defun k-arm-vectors-gone (slot)
             (declare (type (unsigned-byte 32) slot))
             (let ((arm (aref *k-arm* slot)))
               (declare (type ,arm-t arm))
               (dotimes (i 32) (when (or (< i 8) (>= i 16)) (setf (aref (,arm-d arm) i) 0))))
             nil)

           (defun k-arm-park (slot)
             (declare (type (unsigned-byte 32) slot))
             (let ((arm (aref *k-arm* slot))
                   (pc (wrap 32 (aref *k-svc-pc* slot))))
               (declare (type ,arm-t arm) (type (unsigned-byte 32) pc))
               (setf (,arm-pc arm) pc (,arm-npc arm) pc)
               nil))

           (defun k-arm-svc-num-at (slot)
             (declare (type (unsigned-byte 32) slot))
             (let* ((arm (aref *k-arm* slot))
                    (pc (aref *k-svc-pc* slot)))
               (declare (type ,arm-t arm) (type (unsigned-byte 64) pc))
               (if (logbitp 5 (,arm-cpsr arm))
                   (wr8 pc)
                   (logand (wr32 pc) #xFFFFFF))))

           (defun k-arm-context (slot out inside w)
             (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) out) (type (unsigned-byte 8) w))
             (let ((arm (aref *k-arm* slot)))
               (declare (type ,arm-t arm))
               (dotimes (i 15)
                 (when (or (not inside) (>= i 4))
                   (ww64 (+ out (* 8 i)) (wrap 64 (aref (,arm-r arm) i)))))
               (ww64 (+ out #x100) (if (and inside (/= w wait-request)) (aref *k-svc-pc* slot) (wrap 64 (,arm-pc arm))))
               (ww32 (+ out #x108) (,arm-cpsr arm))
               (dotimes (i 16)
                 (when (or (not inside) (and (>= i 4) (< i 8)))
                   (ww64 (+ out #x110 (* 16 i)) (aref (,arm-d arm) (* 2 i)))
                   (ww64 (+ out #x118 (* 16 i)) (aref (,arm-d arm) (+ (* 2 i) 1)))))
               (ww32 (+ out #x310) (,arm-fpscr arm))
               (ww32 (+ out #x314) (,arm-fpscr arm))
               (ww64 (+ out #x318) (wrap 64 (,arm-tpidrurw arm))))
             nil)

           (defun k-arm-fault-trace (slot)
             (declare (type (unsigned-byte 32) slot))
             (let* ((arm (aref *k-arm* slot))
                    (pc (wrap 64 (,arm-pc arm)))
                    (lr (wrap 64 (aref (,arm-r arm) 14)))
                    (sp (wrap 64 (aref (,arm-r arm) 13))))
               (declare (type ,arm-t arm) (type (unsigned-byte 64) pc lr sp))
               (host-write-string "nx: [trace] thread ")
               (host-write-udec (aref *k-id* slot))
               (host-write-string ", a32 exception at ")
               (host-write-hex pc 8) (say-module-at pc)
               (host-write-string ", cpsr ") (host-write-hex (,arm-cpsr arm) 8)
               (host-write-string ", lr ") (host-write-hex lr 8) (say-module-at lr)
               (say 0 ", sp " (hex sp 8))
               (dotimes (row 4)
                 (host-write-string "nx: [trace]  ")
                 (dotimes (k 4)
                   (let ((i (+ (* row 4) k)))
                     (when (< i 15)
                       (host-write-string (if (< i 10) " r0" " r"))
                       (host-write-udec i)
                       (host-write-string " ")
                       (host-write-hex (aref (,arm-r arm) i) 8))))
                 (host-newline))
               (host-write-string "nx: [trace]   pc in ") (say-symbol-at pc) (host-newline)
               (host-write-string "nx: [trace]   lr in ") (say-symbol-at (logand lr #xFFFFFFFE)) (host-newline)
               (say-words-around pc)
               (when (= pc 0) (import-trace 1))
               nil))

           (defun k-arm-break-trace (slot reason info size)
             (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) reason info size))
             (let* ((arm (aref *k-arm* slot))
                    (pc (aref *k-svc-pc* slot))
                    (lr (wrap 64 (aref (,arm-r arm) 14))))
               (declare (type ,arm-t arm) (type (unsigned-byte 64) pc lr))
               (say 0 "nx: [trace] thread " (udec (aref *k-id* slot)) ", svcBreak (a32) at " (hex pc 8)
                    ", lr " (hex lr 8) ", reason " (hex reason 8) ", info " (hex info 8)
                    ", size " (hex size 8))
               (host-write-string "nx: [trace]   regs")
               (dotimes (i 15)
                 (host-write-string " r") (host-write-udec i) (host-write-string " ")
                 (host-write-hex (aref (,arm-r arm) i) 8))
               (host-newline)
               (host-write-string "nx: [trace]   pc in ") (say-symbol-at pc) (host-newline)
               (host-write-string "nx: [trace]   lr in ") (say-symbol-at (logand lr #xFFFFFFFE)) (host-newline)
               nil))

           (defun ,a32-counter (cpu)
             (declare (type ,arm-t cpu) (ignore cpu))
             (if (sched-host-mode-p) (host-a64-counter +a64-cntfrq+) (clock-ticks +a64-cntfrq+)))))
      `(progn
         (defun proc32-p () nil)
         (defun k-reg (slot i)
           (declare (type (unsigned-byte 32) slot i))
           (aref (a64-x (aref *k-cpu* slot)) i))
         (defun k-set-reg (slot i v)
           (declare (type (unsigned-byte 32) slot i) (type (unsigned-byte 64) v))
           (setf (aref (a64-x (aref *k-cpu* slot)) i) v)
           nil)
         (defun k-pc (slot)
           (declare (type (unsigned-byte 32) slot))
           (a64-pc (aref *k-cpu* slot)))
         (defun k-lr (slot)
           (declare (type (unsigned-byte 32) slot))
           (aref (a64-x (aref *k-cpu* slot)) 30))
         (defun k-sp (slot)
           (declare (type (unsigned-byte 32) slot))
           (aref (a64-x (aref *k-cpu* slot)) 31))
         (defun k-exc (slot)
           (declare (type (unsigned-byte 32) slot))
           (a64-exc (aref *k-cpu* slot)))
         (defun k-arm-setup (slot) (declare (type (unsigned-byte 32) slot) (ignore slot)) nil)
         (defun k-arm-step (slot max) (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) max) (ignore slot max)) 0)
         (defun k-arm-call-p (slot) (declare (type (unsigned-byte 32) slot) (ignore slot)) nil)
         (defun k-arm-fault-p (slot) (declare (type (unsigned-byte 32) slot) (ignore slot)) nil)
         (defun k-arm-clear-exc (slot) (declare (type (unsigned-byte 32) slot) (ignore slot)) nil)
         (defun k-arm-svc-enter (slot) (declare (type (unsigned-byte 32) slot) (ignore slot)) 0)
         (defun k-arm-svc-finish (slot) (declare (type (unsigned-byte 32) slot) (ignore slot)) nil)
         (defun k-arm-vectors-gone (slot) (declare (type (unsigned-byte 32) slot) (ignore slot)) nil)
         (defun k-arm-park (slot) (declare (type (unsigned-byte 32) slot) (ignore slot)) nil)
         (defun k-arm-svc-num-at (slot) (declare (type (unsigned-byte 32) slot) (ignore slot)) 0)
         (defun k-arm-context (slot out inside w)
           (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) out) (type (unsigned-byte 8) w)
                    (ignore slot out inside w))
           nil)
         (defun k-arm-fault-trace (slot) (declare (type (unsigned-byte 32) slot) (ignore slot)) nil)
         (defun k-arm-break-trace (slot reason info size)
           (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) reason info size)
                    (ignore slot reason info size))
           nil))))

(define-horizon-a32-helpers)
;; 1: SetThreadActivity paused the thread. The deterministic mode does not pick it; in the host mode it waits at its
;; next SVC (wait-pause)
(defparameter *k-suspended* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *k-parked* 0)      ; 1: the SVC that runs now parked its request (request-park)
(defparameter *k-todo* 0)        ; 1: the SVC that runs now has no answer for its arguments (info.lisp's GetInfo)

;;; ---- handles ---------------------------------------------------------------------------------

(defconstant handle-max 512)
(defconstant handle-thread 0)    ; the kinds of object a handle names: a thread slot
(defconstant handle-session 1)   ; an IPC session (src/os/horizon/ipc/object.lisp)
(defconstant handle-das 15)      ; a device address space slot (svc_extra.lisp)
(defconstant handle-debug 18)
(defconstant handle-child-proc 19)
(defconstant handle-none #xFFFFFFFF)   ; handle-object's answer when the handle names no object of the kind
(declaim (type (simple-array (unsigned-byte 8) (512)) *h-used* *h-kind*)
         (type (simple-array (unsigned-byte 32) (512)) *h-slot*)   ; an event's index passes 255
         (type (simple-array (unsigned-byte 16) (512)) *h-serial*)
         (type (unsigned-byte 16) *h-next*))
(defparameter *h-used* (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *h-slot* (make-array 512 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *h-kind* (make-array 512 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *h-serial* (make-array 512 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *h-next* 1)

(defun handle-new-kind (kind index)
  "a handle to the object INDEX of KIND -> the handle, or 0 when the table is full"
  (declare (type (unsigned-byte 32) kind index))
  (dotimes (i handle-max 0)
    (when (= (aref *h-used* i) 0)
      (setf (aref *h-used* i) 1 (aref *h-slot* i) index (aref *h-kind* i) kind (aref *h-serial* i) *h-next*)
      (setq *h-next* (if (>= *h-next* #x7FFF) 1 (+ *h-next* 1)))
      (return (logior (ash (aref *h-serial* i) 15) i)))))

(defun handle-count ()
  "how many handles are open"
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (dotimes (i handle-max n) (when (= (aref *h-used* i) 1) (incf n)))))

(defun handle-new (slot)
  "a handle to thread SLOT -> the handle, or 0 when the table is full"
  (declare (type (unsigned-byte 32) slot))
  (handle-new-kind handle-thread slot))

(defun handle-index (h)
  "the table index handle H names, or HANDLE-MAX"
  (declare (type (unsigned-byte 32) h))
  (let ((i (logand h #x7FFF)))
    (if (and (< i handle-max) (= (aref *h-used* i) 1) (= (aref *h-serial* i) (ash h -15)))
        i
        handle-max)))

(defun handle-object (h kind)
  "the index of the object of KIND handle H names, or HANDLE-NONE (no such
   handle, or one of another kind)"
  (declare (type (unsigned-byte 32) h kind))
  (let ((i (handle-index h)))
    (if (or (= i handle-max) (/= (aref *h-kind* i) kind)) handle-none (aref *h-slot* i))))

(defun thread-handle (h)
  "the slot of the thread handle H names (the pseudo-handle: the caller), or THREAD-MAX"
  (declare (type (unsigned-byte 32) h))
  (if (= h +pseudo-thread+)
      *thr-current*
      (let ((i (handle-object h handle-thread)))
        (if (= i handle-none) thread-max i))))

(defun thread-object (h)
  "as thread-handle, but a pseudo-handle names no object to wait on"
  (declare (type (unsigned-byte 32) h))
  (if (= h +pseudo-thread+) thread-max (thread-handle h)))

;;; ---- life and death --------------------------------------------------------------------------

(defun free-slot ()
  (dotimes (i thread-max thread-max)
    (when (= (aref *thr-state* i) thread-free) (return i))))

(defun thread-live-count ()
  "number of live threads (created, ready, or waiting; neither free nor zombie)"
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (dotimes (i thread-max n)
      (unless (or (= (aref *thr-state* i) thread-free) (= (aref *thr-state* i) thread-zombie))
        (setq n (+ n 1))))))

(defun thread-new (entry arg stack prio core)
  "a thread, not started, with a handle -> its slot, or THREAD-MAX when no
   slot or handle is left"
  (declare (type (unsigned-byte 64) entry arg stack) (type (signed-byte 32) prio core))
  (let ((slot (free-slot)))
    (if (= slot thread-max)
        thread-max
        (let ((h (handle-new slot)))
          (if (= h 0)
              thread-max
              (let ((tls (+ +tls-base+ (* slot +tls-size+))))
                (declare (type (unsigned-byte 64) tls))
                (setf (aref *thr-state* slot) thread-created (aref *thr-fresh* slot) 0
                      (aref *thr-wait* slot) wait-none (aref *thr-prio* slot) prio
                      (aref *thr-core* slot) core (aref *thr-mask* slot) (ash 1 core)
                      (aref *thr-stamp* slot) 0
                      (aref *k-entry* slot) entry (aref *k-arg* slot) arg (aref *k-stack* slot) stack
                      (aref *k-tls* slot) tls
                      (aref *k-handle* slot) h (aref *k-ideal* slot) core
                      (aref *k-closed* slot) 0 (aref *k-main* slot) 0 (aref *k-cancel* slot) 0
                      (aref *k-suspended* slot) 0 (aref *k-in-exc* slot) 0 (aref *k-exc-ctx* slot) 0
                      (aref *k-base-prio* slot) prio (aref *k-lock-owner* slot) thread-max
                      (aref *k-id* slot) *k-next-id*)
                (ww32 (+ tls +tls-own-handle+) h)
                (setq *k-next-id* (+ *k-next-id* 1))
                slot))))))

(defun thread-start (slot)
  "SLOT runs: its registers are set when it first does"
  (declare (type (unsigned-byte 32) slot))
  (setf (aref *thr-state* slot) thread-ready (aref *thr-fresh* slot) 1)
  (sched-ready-bit-set slot)
  (sched-spawn-arm)
  (when (< (aref *thr-prio* slot) (aref *thr-prio* *thr-current*))
    (setq *sched-switch* 1)))

(defun thread-exit (slot)
  "SLOT ends: a zombie while a handle names it, its handle signaled"
  (declare (type (unsigned-byte 32) slot))
  (setf (aref *thr-state* slot) (if (= (aref *k-closed* slot) 1) thread-free thread-zombie)
        (aref *thr-wait* slot) wait-none)
  (sched-ready-bit-clear slot)
  (sync-thread-exited slot)
  (when (= slot *thr-current*) (setq *sched-switch* 1)))

;;; ---- a request that waits in the kernel ------------------------------------------------------
;;;
;;; A service whose answer must wait for an event of its own (nvdrv's blocking syncpoint waits, in
;;; an mle build) parks the request, as the console's server holds its reply: (request-park obj
;;; timeout) blocks the calling thread with the kind WAIT-REQUEST on OBJ, a word of the service's,
;;; for at most TIMEOUT microseconds (0: no deadline), and puts its pc back on the SVC. *K-PARKED* is
;;; then 1, and the IPC area writes no reply. Whoever ends the wait calls (request-resume slot) (each
;;; parked request: do-parked-requests); a deadline that passes does the same, and marks the thread
;;; late (os-timeout). The thread then runs the SVC again: the request comes once more, and the
;;; service answers it now, (request-late-p) telling whether its time ran out. The mark lives until
;;; an SVC of the thread ends with no new park (os-call).

(defun request-park (obj timeout)
  "the calling thread's request waits for OBJ, at most TIMEOUT microseconds (0: no deadline); its SVC runs again"
  (declare (type (unsigned-byte 64) obj timeout))
  (if (proc32-p)
      (k-arm-park *thr-current*)
      (let ((cpu (aref *k-cpu* *thr-current*)))
        (setf (a64-pc cpu) (wrap 64 (- (a64-pc cpu) 4)))))
  (sched-block *thr-current* wait-request obj timeout)
  (setq *k-parked* 1)
  nil)

(defun request-late-p ()
  "T when the calling thread's parked request came again because its time ran out"
  (= (aref *k-late* *thr-current*) 1))

(defun request-resume (slot)
  "the request parked by thread SLOT comes again"
  (declare (type (unsigned-byte 32) slot))
  (sched-resume slot))

;; (do-parked-requests (slot obj) body...): BODY for each thread SLOT whose request is parked on OBJ
(defmacro do-parked-requests ((slot obj) &body body)
  (let ((w (gensym "WORD")) (b (gensym "BITS")))
    `(when (sched-waiting-bits-any-p)
       (dotimes (,w 4)
         (let ((,b (aref *thr-waiting-bits* ,w)))
           (declare (type (unsigned-byte 64) ,b))
           (loop while (/= ,b 0) do
             (let ((,slot (+ (* ,w 64) (ctz 64 ,b))))
               (declare (type (unsigned-byte 32) ,slot))
               (setq ,b (logand ,b (- ,b 1)))
               (if (/= (aref *thr-state* ,slot) thread-waiting)
                   (sched-wait-bit-clear ,slot)
                   (when (= (aref *thr-wait* ,slot) wait-request)
                     (let ((,obj (aref *thr-wobj* ,slot)))
                       (declare (type (unsigned-byte 64) ,obj))
                       ,@body))))))))))

;;; ---- the boot --------------------------------------------------------------------------------

(defun kernel-reset ()
  (sched-threads-reset)
  (sched-reset)
  ;; declarative Horizon syncpoint & futex hints for core:concplan (latency weights & multi-handle mux)
  (sched-conc-set-kind-hint wait-lock 4 0)
  (sched-conc-set-kind-hint wait-addr 4 0)
  (sched-conc-set-kind-hint wait-cv 2 0)
  (sched-conc-set-kind-hint wait-sync 2 1)
  (sched-conc-set-kind-hint wait-ipc 2 1)
  (sched-conc-set-kind-hint wait-reply 2 1)
  (clock-reset)
  (dotimes (i handle-max)
    (setf (aref *h-used* i) 0 (aref *h-slot* i) 0 (aref *h-kind* i) 0 (aref *h-serial* i) 0))
  (dotimes (i thread-max)
    (setf (aref *k-entry* i) 0 (aref *k-arg* i) 0 (aref *k-stack* i) 0 (aref *k-tls* i) 0
          (aref *k-reply-buf* i) 0 (aref *k-reply-size* i) 0
          (aref *k-handle* i) 0 (aref *k-ideal* i) 0 (aref *k-closed* i) 0 (aref *k-main* i) 0 (aref *k-late* i) 0
          (aref *k-cancel* i) 0 (aref *k-id* i) 0 (aref *k-base-prio* i) 0 (aref *k-lock-owner* i) thread-max
          (aref *k-suspended* i) 0 (aref *k-wait-seq* i) 0
          (aref *k-in-exc* i) 0 (aref *k-exc-ctx* i) 0 (aref *k-svc-pc* i) 0
          (aref *k-hook-weak-ok* i) 0 (aref *k-weak-yield-budget* i) 0
          (aref *k-weak-heap-lo* i) 0 (aref *k-weak-heap-hi* i) 0
          (aref *k-weak-vm-gen* i) 0 (aref *k-weak-vm-next* i) 0
          (aref *k-weak-qm-gen* i) 0 (aref *k-weak-qm-next* i) 0
          (aref *k-stack-lo* i) 0 (aref *k-stack-size* i) 0 (aref *k-stack-vm-gen* i) 0))
  (dotimes (i (* thread-max +k-weak-vm-slots+))
    (setf (aref *k-weak-vm-lo* i) 0 (aref *k-weak-vm-hi* i) 0))
  (dotimes (i (* thread-max +k-weak-qm-slots+))
    (setf (aref *k-weak-qm-lo* i) 0 (aref *k-weak-qm-hi* i) 0
          (aref *k-weak-qm-state* i) 0 (aref *k-weak-qm-attr* i) 0 (aref *k-weak-qm-perm* i) 0))
  (dotimes (i (* thread-max +wait-handles-max+)) (setf (aref *k-wait-objs* i) #xFFFFFFFF))
  (dotimes (i (* thread-max +k-weak-svc-stride+)) (setf (aref *k-weak-calls* i) 0))
  (dotimes (i (* thread-max 21)) (setf (aref *k-exc-regs* i) 0))
  (event-reset)
  (vm-reset)
  (shm-reset)
  (tmem-reset)
  (codemem-reset)
  (info-reset)
  (ksess-reset)
  (setq *h-next* 1 *k-exit* 0 *k-turn* 0 *k-parked* 0 *k-todo* 0 *k-hbl* 0 *k-return* 0 *k-loader-handles* 0
        *k-next-id* #x50 *k-svc-switched* 0))

(defun kernel-boot (entry arg stack prio core)
  "the process's main thread, ready at ENTRY with ARG in X0, its handle in
   X1 and its stack pointer at STACK (the NPDM's priority and core) -> its
   handle, or 0"
  (declare (type (unsigned-byte 64) entry arg stack) (type (signed-byte 32) prio core))
  (let ((slot (thread-new entry arg stack prio core)))
    (if (= slot thread-max)
        0
        (progn
          (setf (aref *k-main* slot) 1)
          (setq *thr-current* slot)
          (thread-start slot)
          (aref *k-handle* slot)))))

(defun kernel-run (max)
  "run the process's threads for at most MAX instructions -> the number run
   (*SCHED-STOP* says why the run stopped)"
  (declare (type (unsigned-byte 64) max))
  (sched-loop max))

;;; ---- the machinery's hooks -------------------------------------------------------------------

(defun os-setup (slot)
  "the registers a thread starts with: X0/R0 its argument (the main thread's X1/R1
   its handle), SP its stack, PC its entry, TPIDRRO_EL0/TPIDRURO its TLS"
  (declare (type (unsigned-byte 32) slot))
  (if (proc32-p)
      (k-arm-setup slot)
      (let ((cpu (aref *k-cpu* slot)))
        (dotimes (i 32) (setf (aref (a64-x cpu) i) 0))
        (setf (aref (a64-x cpu) 0) (aref *k-arg* slot)
              (aref (a64-x cpu) 31) (aref *k-stack* slot)
              (a64-pc cpu) (aref *k-entry* slot) (a64-npc cpu) (aref *k-entry* slot)
              (a64-nzcv cpu) 0 (a64-exc cpu) 0 (a64-excl-on cpu) 0
              (a64-tpidr cpu) 0 (a64-tpidrro cpu) (aref *k-tls* slot))
        (when (= (aref *k-main* slot) 1)
          (setf (aref (a64-x cpu) 1) (if (= *k-hbl* 1) #xFFFFFFFFFFFFFFFF (aref *k-handle* slot))
                (aref (a64-x cpu) 30) *k-return*))
        (vm-record-stack slot (aref *k-stack* slot))
        (os-stack-sync cpu (aref *k-stack-lo* slot) (aref *k-stack-size* slot))
        nil)))

(defun os-call-p (slot)
  (declare (type (unsigned-byte 32) slot))
  (if (proc32-p)
      (k-arm-call-p slot)
      (= (a64-exc (aref *k-cpu* slot)) +exc-syscall+)))

;; an SVC of +HOOK-TRAP+ or above is no SVC of Horizon's: the nn hooks'
;; trap at a hooked function's entry (src/os/horizon/nn/hook.lisp, which
;; defines this again) -> 0, or 2 when nothing answers it
(defconstant +hook-trap+ #x8000)
(declaim (notinline hook-trap hook-trap-weak hook-weak-allow-p hook-suspend-save hook-suspend-restore
                    ipc-suspend-save ipc-suspend-restore))
(defun hook-suspend-save (slot)
  "Under sched_lock: save and zero active nn hook globals for thread SLOT before releasing sched_lock."
  (declare (type (unsigned-byte 32) slot) (ignorable slot))
  nil)
(defun hook-suspend-restore (slot)
  "Under sched_lock: restore active nn hook globals for thread SLOT after re-acquiring sched_lock."
  (declare (type (unsigned-byte 32) slot) (ignorable slot))
  nil)
(defun ipc-suspend-save (slot)
  "Under sched_lock: save active HIPC/CMIF request/reply globals for thread SLOT before releasing sched_lock."
  (declare (type (unsigned-byte 32) slot) (ignorable slot))
  nil)
(defun ipc-suspend-restore (slot)
  "Under sched_lock: restore active HIPC/CMIF request/reply globals for thread SLOT after re-acquiring sched_lock."
  (declare (type (unsigned-byte 32) slot) (ignorable slot))
  nil)

(defmacro horizon-without-machine (type &body body)
  "Run BODY with the machine scheduler lock released (host-thread mode), preserving active hook/IPC/kernel state."
  (let ((me (gensym "ME")) (who (gensym "WHO")) (saved (gensym "CUR"))
        (kp (gensym "KP")) (kt (gensym "KT")) (ks (gensym "KS")) (res (gensym "RES")))
    `(if (and (sched-host-mode-p) (= (host-sched-held) 1))
         (let* ((,me (host-sched-self))
                (,who (if (< ,me thread-max) ,me thread-max))
                (,saved *thr-current*)
                (,kp *k-parked*) (,kt *k-todo*) (,ks *k-svc-switched*)
                (,res 0))
           (declare (type (unsigned-byte 32) ,me ,who ,saved)
                    (type (unsigned-byte 8) ,kp ,kt ,ks)
                    (type ,type ,res))
           (when (< ,me thread-max)
             (hook-suspend-save ,me)
             (ipc-suspend-save ,me))
           (setq *k-parked* 0 *k-todo* 0 *k-svc-switched* 0)
           (sched-host-unlock-step)
           (setq ,res (without-lock (machine) ,@body))
           (sched-host-relock-step ,saved)
           (loop while (and (= *sched-world-stop* 1) (/= sched::*sched-world-who* ,me))
                 do (sched-park-world-wait ,who +sched-lc-step+))
           (setq *thr-current* ,saved
                 *k-parked* ,kp *k-todo* ,kt *k-svc-switched* ,ks)
           (when (< ,me thread-max)
             (ipc-suspend-restore ,me)
             (hook-suspend-restore ,me))
           ,res)
         (without-lock (machine) ,@body))))
(defun hook-trap (cpu n)
  (declare (type a64 cpu) (type (unsigned-byte 32) n) (ignorable cpu n))
  2)
(defun hook-trap-weak (slot cpu pc n)
  "Weak lock-free dispatch for nn hook SVC #N (>= +HOOK-TRAP+); os.horizon.nn defines this again."
  (declare (type (unsigned-byte 32) slot n) (type a64 cpu) (type (unsigned-byte 64) pc)
           (ignorable slot cpu pc n))
  os-call-not-weak)
(defun hook-weak-allow-p ()
  "Under sched_lock: T when boot-frozen nn hook sites are still clean; os.horizon.nn defines this again."
  nil)

;; the nn hooks put in the program's modules at its boot (boot.lisp): none here; in a build with the hle
;; switch, src/os/horizon/nn/dispatch.lisp defines this again
(declaim (notinline hook-install))
(defun hook-install () nil)

;; check [ADDR, ADDR + SIZE) for overwritten native hook entries (mod detours); weak default is a no-op
(declaim (notinline hook-restore))
(defun hook-restore (addr size)
  (declare (type (unsigned-byte 64) addr size) (ignorable addr size))
  nil)

;; the native nn::audio out and stream timers: empty in mle/service-only builds; src/os/horizon/nn defines
;; them again when loaded
(declaim (notinline nn-audio-tick nn-audio-next-deadline))
(defun nn-audio-tick (now)
  (declare (type (unsigned-byte 64) now) (ignorable now))
  nil)
(defun nn-audio-next-deadline () no-deadline)

(defconstant +handle-wait+ #x40000000)
(defconstant +tls-interrupt-flag+ #x102)
(defconstant +k-weak-svc-count+ 12)
;; 16 u64s (128 bytes, two cache lines) per thread slot so neighbouring threads do not false-share counters
(defconstant +k-weak-svc-stride+ 16)
(defconstant +k-weak-yield-cap+ 64)
(defconstant +k-weak-vm-slots+ 4)
(defconstant +k-weak-qm-slots+ 4)
(defconstant +k-qm-info-size+ 40)
(declaim (type (simple-array (unsigned-byte 64) (4096)) *k-weak-calls*)
         (type (simple-array (unsigned-byte 8) (256)) *k-hook-weak-ok* *k-weak-declined*
               *k-weak-vm-next* *k-weak-qm-next*)
         (type (simple-array (unsigned-byte 16) (256)) *k-weak-yield-budget*)
         (type (simple-array (unsigned-byte 64) (256)) *k-weak-heap-lo* *k-weak-heap-hi*
               *k-weak-vm-gen* *k-weak-qm-gen*)
         (type (simple-array (unsigned-byte 64) (1024)) *k-weak-vm-lo* *k-weak-vm-hi*
               *k-weak-qm-lo* *k-weak-qm-hi*)
         (type (simple-array (unsigned-byte 32) (1024)) *k-weak-qm-state*)
         (type (simple-array (unsigned-byte 8) (1024)) *k-weak-qm-attr* *k-weak-qm-perm*))
(defparameter *k-weak-calls* (make-array 4096 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *k-hook-weak-ok* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *k-weak-declined* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *k-weak-yield-budget* (make-array 256 :element-type '(unsigned-byte 16) :initial-element 0))
(defparameter *k-weak-heap-lo* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *k-weak-heap-hi* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *k-weak-vm-lo* (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *k-weak-vm-hi* (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *k-weak-vm-gen* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *k-weak-vm-next* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *k-weak-qm-lo* (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *k-weak-qm-hi* (make-array 1024 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *k-weak-qm-state* (make-array 1024 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *k-weak-qm-attr* (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *k-weak-qm-perm* (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 0))
(defparameter *k-weak-qm-gen* (make-array 256 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *k-weak-qm-next* (make-array 256 :element-type '(unsigned-byte 8) :initial-element 0))
(define-run-variables *k-weak-calls* *k-weak-yield-budget* *k-weak-heap-lo* *k-weak-heap-hi*
                      *k-weak-vm-lo* *k-weak-vm-hi* *k-weak-vm-gen* *k-weak-vm-next*
                      *k-weak-qm-lo* *k-weak-qm-hi* *k-weak-qm-state* *k-weak-qm-attr* *k-weak-qm-perm*
                      *k-weak-qm-gen* *k-weak-qm-next* *k-weak-declined*)
;; host-a64-counter reads the host's monotonic clock directly without machine-state locks
(lock-free-hosts host-a64-counter)
;; what os-call-weak may touch without the machine lock: each thread's own state and boot-frozen flags
(weak-globals :own *k-cpu* *k-svc-pc* *k-late* *k-id* *k-tls* *k-handle* *k-weak-calls* *k-hook-weak-ok* *k-weak-declined*
                   *k-weak-yield-budget* *k-weak-heap-lo* *k-weak-heap-hi*
                   *k-weak-vm-lo* *k-weak-vm-hi* *k-weak-vm-gen* *k-weak-vm-next*
                   *k-weak-qm-lo* *k-weak-qm-hi* *k-weak-qm-state* *k-weak-qm-attr* *k-weak-qm-perm*
                   *k-weak-qm-gen* *k-weak-qm-next*)
(weak-globals :frozen *npdm-is64* *horizon-trace*)

(defun k-weak-svc-count (which)
  "weak calls completed without the machine lock for Horizon weak SVC slot WHICH (0..11)"
  (declare (type (unsigned-byte 32) which))
  (let ((n 0))
    (declare (type (unsigned-byte 64) n))
    (dotimes (slot thread-max n)
      (setq n (wrap 64 (+ n (aref *k-weak-calls* (+ (* slot +k-weak-svc-stride+) which))))))))

(defun k-weak-svc-kinds ()
  "how many of the weakened Horizon A64 SVCs ran at least once without the machine lock"
  (let ((n 0))
    (declare (type (unsigned-byte 32) n))
    (dotimes (k +k-weak-svc-count+ n)
      (when (> (k-weak-svc-count k) 0) (setq n (+ n 1))))))

(defun thread-current-core (slot)
  "virtual core SLOT is currently executing on: its held core in host mode, else *THR-CORE*"
  (declare (type (unsigned-byte 32) slot))
  (let ((held (aref *thr-held-core* slot)))
    (declare (type (signed-byte 32) held))
    (if (>= held 0) held (aref *thr-core* slot))))

(defun os-weak-allow-p (slot)
  "under sched_lock before an unlocked turn: disable weak dispatch when SetThreadActivity paused SLOT,
   and snapshot whether boot-frozen nn hook sites are clean, the per-turn weak yield budget, and
   verified mapped ranges for SLOT's unlocked turn."
  (declare (type (unsigned-byte 32) slot))
  (setf (aref *k-hook-weak-ok* slot) (if (hook-weak-allow-p) 1 0)
        (aref *k-weak-declined* slot) 0
        (aref *k-weak-yield-budget* slot)
        (if (and (sched-host-mode-p) (not (sched-host-core-waiters-p))) +k-weak-yield-cap+ 0)
        (aref *k-weak-heap-lo* slot) (aspace-heap-base)
        (aref *k-weak-heap-hi* slot) (vm-heap-end))
  (let ((gen (vm-unmap-gen)))
    (declare (type (unsigned-byte 64) gen))
    (when (/= (aref *k-weak-vm-gen* slot) gen)
      (let ((vbase (* slot +k-weak-vm-slots+)))
        (declare (type (unsigned-byte 32) vbase))
        (dotimes (k +k-weak-vm-slots+)
          (setf (aref *k-weak-vm-lo* (+ vbase k)) 0
                (aref *k-weak-vm-hi* (+ vbase k)) 0))
        (setf (aref *k-weak-vm-next* slot) 0
              (aref *k-weak-vm-gen* slot) gen)))
    (when (and (not (proc32-p)) (/= (aref *k-stack-vm-gen* slot) gen))
      (vm-record-stack slot (aref *k-stack* slot))))
  (let ((cgen (vm-change-gen)))
    (declare (type (unsigned-byte 64) cgen))
    (when (/= (aref *k-weak-qm-gen* slot) cgen)
      (let ((qbase (* slot +k-weak-qm-slots+)))
        (declare (type (unsigned-byte 32) qbase))
        (dotimes (k +k-weak-qm-slots+)
          (setf (aref *k-weak-qm-lo* (+ qbase k)) 0
                (aref *k-weak-qm-hi* (+ qbase k)) 0))
        (setf (aref *k-weak-qm-next* slot) 0
              (aref *k-weak-qm-gen* slot) cgen))))
  (= (aref *k-suspended* slot) 0))

;; What an SVC leaves of the registers that a function need not keep [AMS, kern_svc_handlers_asm.s at 3e89150,
;; svc_codegen_impl_layout_conversion.hpp]. A 64-bit program finds 0 in x8 to x17 after each one, and 0 in those of
;; x0 to x7 where the SVC answers nothing (cleared by DEFSVC and OS-CALL-WEAK-DONE), but not after
;; ReturnFromException, which restores x0 to x8 from ExceptionInfo and x9 to x29 from the saved exception frame.
;; When the thread was switched meanwhile (or an HLE server answered a request), v0 to v7 and v16 to v31 are 0 too
;; (d0 to d7 and d16 to d31 of a 32-bit program, whose r0 to r3 and taken r4 to r7 are cleared where unused while
;; other core registers come back), but not in its exception handler.
(declaim (inline svc-x-gone))
(defun svc-x-gone (cpu)
  "x8 to x17 of CPU, after an SVC of a 64-bit program"
  (declare (type a64 cpu))
  (dotimes (i 10) (setf (aref (a64-x cpu) (+ i 8)) 0))
  nil)

(defun svc-switched-p (slot n)
  "T when thread SLOT was switched during its SVC N: it waits or ended, the scheduler is to pick again, or an HLE
   service answered a SendSyncRequest (where the console's server thread ran; kernel-refused requests do not switch)"
  (declare (type (unsigned-byte 32) slot n) (ignorable n))
  (or (/= (aref *thr-state* slot) thread-ready) (= *sched-switch* 1) (= *k-svc-switched* 1)))

(defun svc-vectors-gone (slot cpu)
  "the vector registers of thread SLOT (CPU) after an SVC during which it was switched"
  (declare (type (unsigned-byte 32) slot) (type a64 cpu))
  (cond ((= (aref *k-in-exc* slot) 1) nil)
        ((proc32-p) (k-arm-vectors-gone slot))
        (t (dotimes (i 32 nil) (when (or (< i 8) (>= i 16)) (setf (aref (a64-v cpu) i) 0))))))

(defun svc-registers-gone (slot cpu n)
  "the registers of thread SLOT (CPU) after its SVC N, wherever its code ran; ReturnFromException left the frame's"
  (declare (type (unsigned-byte 32) slot n) (type a64 cpu))
  (when (/= n #x28)
    (unless (proc32-p) (svc-x-gone cpu))
    (when (svc-switched-p slot n) (svc-vectors-gone slot cpu)))
  (setq *k-svc-switched* 0)
  nil)

(declaim (inline os-call-weak-done))
(defun os-call-weak-done (slot cpu pc base which keep)
  "the end of call WHICH of OS-CALL-WEAK's six, at PC: past the SVC, counted from BASE on, clearing x[KEEP]..x17 -> 0"
  (declare (type (unsigned-byte 32) slot base which keep) (type a64 cpu) (type (unsigned-byte 64) pc))
  (setf (aref *k-svc-pc* slot) pc (a64-exc cpu) 0 (a64-pc cpu) (wrap 64 (+ pc 4))
        (aref *k-late* slot) 0
        (aref *k-weak-calls* (+ base which)) (wrap 64 (+ (aref *k-weak-calls* (+ base which)) 1)))
  (dotimes (i (- 18 keep)) (setf (aref (a64-x cpu) (+ keep i)) 0))
  0)

(declaim (inline k-weak-range-mapped-p k-weak-addr-mapped-p))
(defun k-weak-range-mapped-p (slot addr size)
  "T when [ADDR, ADDR + SIZE) lies inside SLOT's snapshotted mapped heap or 4-slot verified VM cache"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) addr size))
  (let ((end (wrap 64 (+ addr size))))
    (declare (type (unsigned-byte 64) end))
    (when (< end addr)
      (return-from k-weak-range-mapped-p nil))
    (let ((hlo (aref *k-weak-heap-lo* slot))
          (hhi (aref *k-weak-heap-hi* slot)))
      (declare (type (unsigned-byte 64) hlo hhi))
      (when (and (> hhi hlo) (>= addr hlo) (<= end hhi))
        (return-from k-weak-range-mapped-p t)))
    (let ((vbase (* slot +k-weak-vm-slots+)))
      (declare (type (unsigned-byte 32) vbase))
      (dotimes (k +k-weak-vm-slots+ nil)
        (let ((vlo (aref *k-weak-vm-lo* (+ vbase k)))
              (vhi (aref *k-weak-vm-hi* (+ vbase k))))
          (declare (type (unsigned-byte 64) vlo vhi))
          (when (and (> vhi vlo) (>= addr vlo) (<= end vhi))
            (return-from k-weak-range-mapped-p t)))))))

(defun k-weak-addr-mapped-p (slot addr)
  "T when [ADDR, ADDR + 4) lies inside SLOT's snapshotted mapped heap or 4-slot verified VM cache"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) addr))
  (k-weak-range-mapped-p slot addr 4))

(defun os-call-weak (slot)
  "thread SLOT, on its host thread without the machine lock, is at an A64 SVC: handle pure,
   per-thread, and uncontended fast-path SVCs (#x06 QueryMemory(cached), #x0B SleepThread(0/-1/-2),
   #x10 GetCurrentProcessorNumber, #x1A ArbitrateLock(unlocked), #x1B ArbitrateUnlock(uncontended),
   #x1D SignalProcessWideKey(0 waiters), #x1E GetSystemTick, #x25 GetThreadId(self),
   #x36 SynchronizePreemptionState, #x3C KernelDebug, #x3D ChangeKernelTraceState,
   #x5D InvalidateProcessDataCache) and boot-frozen lock-free nn hooks (via hook-trap-weak)
   without taking sched_lock -> 0, or OS-CALL-NOT-WEAK."
  (declare (type (unsigned-byte 32) slot))
  (when (or (proc32-p) (/= *horizon-trace* 0) (/= (aref *k-weak-declined* slot) 0))
    (return-from os-call-weak os-call-not-weak))
  (let* ((cpu (aref *k-cpu* slot))
         (pc (a64-pc cpu))
         (n (ldb (byte 16 5) (wr32 pc)))
         (base (* slot +k-weak-svc-stride+)))
    (declare (type a64 cpu) (type (unsigned-byte 64) pc) (type (unsigned-byte 32) n base))
    (when (>= n +hook-trap+)
      (return-from os-call-weak
        (if (= (aref *k-hook-weak-ok* slot) 1)
            (hook-trap-weak slot cpu pc n)
            os-call-not-weak)))
    (case n
      (#x06 ; svcQueryMemory: 4-entry per-thread :own qm cache validated against atomic VM change gen
       (let ((out (aref (a64-x cpu) 0))
             (addr (aref (a64-x cpu) 2)))
         (declare (type (unsigned-byte 64) out addr))
         (if (and (sched-host-mode-p)
                  (<= out (- (aspace-end) +k-qm-info-size+))
                  (k-weak-range-mapped-p slot out +k-qm-info-size+)
                  (= (aref *k-weak-qm-gen* slot) (host-sched-epoch-get)))
             (let ((qbase (* slot +k-weak-qm-slots+))
                   (hit 0))
               (declare (type (unsigned-byte 32) qbase hit))
               (dotimes (k +k-weak-qm-slots+)
                 (let* ((qi (+ qbase k))
                        (qlo (aref *k-weak-qm-lo* qi))
                        (qhi (aref *k-weak-qm-hi* qi)))
                   (declare (type (unsigned-byte 32) qi) (type (unsigned-byte 64) qlo qhi))
                   (when (and (> qhi qlo) (>= addr qlo) (< addr qhi))
                     (ww64 out qlo)
                     (ww64 (+ out 8) (- qhi qlo))
                     (ww32 (+ out 16) (aref *k-weak-qm-state* qi))
                     (ww32 (+ out 20) (aref *k-weak-qm-attr* qi))
                     (ww32 (+ out 24) (aref *k-weak-qm-perm* qi))
                     (ww32 (+ out 28) 0)
                     (ww32 (+ out 32) 0)
                     (ww32 (+ out 36) 0)
                     (setq hit 1)
                     (return))))
               (if (= hit 1)
                   (progn
                     (setf (aref (a64-x cpu) 0) rc-ok
                           (aref (a64-x cpu) 1) 0)
                     (os-call-weak-done slot cpu pc base 11 2))
                   os-call-not-weak))
             os-call-not-weak)))
      (#x0B ; svcSleepThread(0/-1/-2): yield when no ready peer is parked for a virtual core (bounded per turn)
       (let ((ns (sext 64 (aref (a64-x cpu) 0)))
             (rem (aref *k-weak-yield-budget* slot)))
         (declare (type (signed-byte 64) ns) (type (unsigned-byte 16) rem))
         (cond ((or (not (sched-host-mode-p)) (> ns 0) (< ns -2) (= rem 0)) os-call-not-weak)
               (t (setf (aref *k-weak-yield-budget* slot) (- rem 1))
                  (os-call-weak-done slot cpu pc base 7 0)))))
      (#x10 ; svcGetCurrentProcessorNumber: reads the thread's held virtual core. After another thread
            ; changes this thread's core mask with SetThreadCoreMask, this thread may observe its old
            ; core until the current unlocked turn ends (one turn at most), when sched-host-core-keep-p
            ; sees the held core is outside sched-host-core-mask and releases it.
       (let ((core (aref *thr-held-core* slot)))
         (declare (type (signed-byte 32) core))
         (cond ((< core 0) os-call-not-weak)
               (t (setf (aref (a64-x cpu) 0) (wrap 64 core)) (os-call-weak-done slot cpu pc base 0 1)))))
      (#x1A ; svcArbitrateLock: uncontended fast path when mapped mutex word is 0 or owner without +handle-wait+
       (let ((owner (wrap 32 (aref (a64-x cpu) 0)))
             (addr (aref (a64-x cpu) 1)))
         (declare (type (unsigned-byte 32) owner) (type (unsigned-byte 64) addr))
         (if (and (sched-host-mode-p)
                  (= (logand addr 3) 0)
                  (<= addr (- (aspace-end) 4))
                  (k-weak-addr-mapped-p slot addr)
                  (let ((w (host-wmem-load32 (ldb (byte +aspace-bits+ 0) addr))))
                    (declare (type (unsigned-byte 32) w))
                    (or (= w 0)
                        (and (= (logand owner +handle-wait+) 0) (= w owner)))))
             (progn
               (setf (aref (a64-x cpu) 0) rc-ok)
               (os-call-weak-done slot cpu pc base 8 1))
             os-call-not-weak)))
      (#x1B ; svcArbitrateUnlock: uncontended atomic CAS (own tag without +handle-wait+ -> 0)
       (let ((addr (aref (a64-x cpu) 0))
             (tag (aref *k-handle* slot)))
         (declare (type (unsigned-byte 64) addr) (type (unsigned-byte 32) tag))
         (if (and (sched-host-mode-p)
                  (/= tag 0)
                  (= (logand tag +handle-wait+) 0)
                  (= (logand addr 3) 0)
                  (<= addr (- (aspace-end) 4))
                  (k-weak-addr-mapped-p slot addr)
                  (= (wmem-cas 32 (ldb (byte +aspace-bits+ 0) addr) tag 0) 1))
             (progn
               (setf (aref (a64-x cpu) 0) rc-ok)
               (os-call-weak-done slot cpu pc base 9 1))
             os-call-not-weak)))
      (#x1D ; svcSignalProcessWideKey: lock-free no-op when bucket has 0 waiters and key word is 0
       (let ((key (logand (aref (a64-x cpu) 0) (lognot 3))))
         (declare (type (unsigned-byte 64) key))
         (if (and (sched-host-mode-p)
                  (<= key (- (aspace-end) 4))
                  (k-weak-addr-mapped-p slot key)
                  (= (host-sched-wait-bucket-get (sched-wait-bucket wait-cv key)) 0)
                  (= (host-wmem-load32 (ldb (byte +aspace-bits+ 0) key)) 0))
             (os-call-weak-done slot cpu pc base 10 0)
             os-call-not-weak)))
      (#x1E ; svcGetSystemTick: host monotonic 19.2 MHz counter (lock-free, host mode only)
       (if (sched-host-mode-p)
           (progn
             (setf (aref (a64-x cpu) 0) (host-a64-counter +a64-cntfrq+))
             (os-call-weak-done slot cpu pc base 6 1))
           os-call-not-weak))
      (#x25 ; svcGetThreadId(+pseudo-thread+)
       (cond ((/= (wrap 32 (aref (a64-x cpu) 1)) +pseudo-thread+) os-call-not-weak)
             (t (setf (aref (a64-x cpu) 0) rc-ok (aref (a64-x cpu) 1) (aref *k-id* slot))
                (os-call-weak-done slot cpu pc base 1 2))))
      (#x36 ; svcSynchronizePreemptionState
       (let ((tls (aref *k-tls* slot)))
         (declare (type (unsigned-byte 64) tls))
         (unless (= tls 0)
           (ww8 (+ tls +tls-interrupt-flag+) 0)
           (ww8 (+ tls +tls-interrupt-flag+ 1) 0))
         (os-call-weak-done slot cpu pc base 2 0)))
      (#x3C (os-call-weak-done slot cpu pc base 3 0))       ; svcKernelDebug
      (#x3D (os-call-weak-done slot cpu pc base 4 0))       ; svcChangeKernelTraceState
      (#x5D (setf (aref (a64-x cpu) 0) rc-ok)              ; svcInvalidateProcessDataCache
       (os-call-weak-done slot cpu pc base 5 1))
      (otherwise os-call-not-weak))))

(defun os-call (slot)
  "the SVC thread SLOT stopped on -> 0, or the SCHED-STOP- code that ends the run"
  (declare (type (unsigned-byte 32) slot))
  (if (= (aref *k-suspended* slot) 1)
      ;; paused while it ran guest code (the host mode): it waits before its SVC, its pc on it, and the SVC runs
      ;; when it resumes (ScarletNX's pause_point, before the SVC)
      (progn (if (proc32-p) (k-arm-clear-exc slot) (setf (a64-exc (aref *k-cpu* slot)) 0))
             (sched-block slot wait-pause slot 0)
             (thread-settled slot)
             0)
      (let* ((cpu (aref *k-cpu* slot))
             (n (if (proc32-p)
                    (k-arm-svc-enter slot)
                    (let ((pc (a64-pc cpu)))
                      (setf (aref *k-svc-pc* slot) pc
                            (a64-exc cpu) 0
                            (a64-pc cpu) (wrap 64 (+ pc 4)))
                      (ldb (byte 16 5) (wr32 pc))))))
        (declare (type (unsigned-byte 32) n))
        (setq *k-parked* 0 *k-todo* 0 *k-svc-switched* 0)
        (let ((r (if (and (not (proc32-p)) (>= n +hook-trap+)) (hook-trap cpu n) (svc-dispatch cpu n))))
          ;; a parked request's mark ends with the SVC that answered it
          (when (= *k-parked* 0)
            (when (proc32-p) (k-arm-svc-finish slot))
            (setf (aref *k-late* slot) 0))
          (cond ((= *k-exit* 1) sched-stop-exit)
                ((or (= r 1) (= *k-todo* 1)) sched-stop-syscall-todo)
                ((= r 2) sched-stop-syscall-unknown)
                ((and (not (proc32-p)) (>= n +hook-trap+))
                 (when (/= (aref *k-stack-vm-gen* slot) (vm-unmap-gen))
                   (vm-record-stack slot (aref *k-stack* slot)))
                 0)     ; a function of the SDK, no SVC
                (t (svc-registers-gone slot cpu n)
                   (when (and (not (proc32-p)) (/= (aref *k-stack-vm-gen* slot) (vm-unmap-gen)))
                     (vm-record-stack slot (aref *k-stack* slot)))
                   0))))))

;; A thread's A64 code: until an exception, a jump to 0 or MAX instructions -> how many ran. The
;; interpreter runs them; the recompiler (src/rec/a64x86.lisp, loaded after this) redefines it to run
;; blocks of recompiled code, with the same contract.
(declaim (notinline os-run os-run-host os-stack-sync))
(defun os-run (cpu max)
  (declare (type a64 cpu) (type (unsigned-byte 32) max))
  (a64-run cpu 0 max))

(defun os-run-host (cpu max)
  "host-mode A64 run (redefined by src/rec/a64.lisp to REC-RUN-WEAK when :weak-call is wired)"
  (declare (type a64 cpu) (type (unsigned-byte 32) max))
  (a64-run cpu 0 max))

;; the run summary's lines of that second recompiler: none here
(declaim (notinline os-arm-say-summary))
(defun os-arm-say-summary ()
  nil)

(defun os-stack-sync (cpu lo size)
  "sync per-thread :stack subspace [LO, LO + SIZE) into CPU (redefined by src/rec/a64.lisp to also sync TLS)"
  (declare (type a64 cpu) (type (unsigned-byte 64) lo size))
  (if (and (> size 0) (<= size #xFFFFFFFF) (<= lo (- #xFFFFFFFFFFFFFFFF (- size 1))))
      (setf (a64-stack-neg-lo cpu) (wrap 64 (- lo))
            (a64-stack-neg-size cpu) (wrap 64 (- size)))
      (setf (a64-stack-neg-lo cpu) 0
            (a64-stack-neg-size cpu) 0))
  nil)

(defun k-sync-thread-stack (slot cpu locked)
  "ensure CPU and TLS :stack subspace bounds match SLOT's current mapped stack VMA;
   when LOCKED is non-zero, refreshes stale VMA bounds after memory unmap/remap SVCs"
  (declare (type (unsigned-byte 32) slot) (type a64 cpu) (type (unsigned-byte 8) locked))
  (let ((gen (vm-unmap-gen)))
    (declare (type (unsigned-byte 64) gen))
    (if (= (aref *k-stack-vm-gen* slot) gen)
        (os-stack-sync cpu (aref *k-stack-lo* slot) (aref *k-stack-size* slot))
        (if (/= locked 0)
            (progn
              (vm-record-stack slot (aref *k-stack* slot))
              (os-stack-sync cpu (aref *k-stack-lo* slot) (aref *k-stack-size* slot)))
            (os-stack-sync cpu 0 0))))
  nil)

;; The code at [A, A + SIZE) is gone (ldr:ro's unload of an NRO, src/os/horizon/service/ldr.lisp; a view of code
;; unmapped, codemem.lisp): other code can come to the same addresses later. The interpreter keeps nothing of guest code; the recompiler
;; (src/rec/a64x86.lisp) defines this again, to drop its blocks before the next run.
;; the same for the blocks of a second recompiler, of A32's code: OS-CODE-GONE's redefinition calls it
(declaim (notinline os-arm-code-gone))
(defun os-arm-code-gone (a size)
  (declare (type (unsigned-byte 64) a size) (ignore a size))
  nil)

(declaim (notinline os-code-gone))
(defun os-code-gone (a size)
  (declare (type (unsigned-byte 64) a size) (ignorable a size))
  nil)

;; what the kernel keeps of a 64-bit program at an exception, in ProcessLocalRegion.exception_info
;; ([AMS] libvapours svc_types_common.hpp: data[0x148], exception_info at +0x148..+0x1BF;
;; libmesosphere kern_exception_handlers.cpp: EsrEc_Unknown and EsrEc_BrkInstruction give
;; ExceptionType_InstructionAbort 0x100, x1 = local_region + 0x148, sp = local_region + 0x140).
;; A kit on Horizon reads the frame offsets (tools/ctil/resolute/horizon)
(defconstant exc-type-instruction-abort #x100)
(defconstant exc-local-sp #x140)
(defconstant exc-local-info #x148)
(defconstant exc-frame-lr #x48)
(defconstant exc-frame-sp #x50)
(defconstant exc-frame-pc #x58)
(defconstant exc-frame-pstate #x60)
(defconstant exc-frame-afsr0 #x64)
(defconstant exc-frame-afsr1 #x68)
(defconstant exc-frame-esr #x6C)
(defconstant exc-frame-far #x70)

(defun horizon-guest-fault-p (e)
  "true when A64 exception code E is a real guest fault deliverable to Horizon userland"
  (declare (type (unsigned-byte 8) e))
  (or (= e +exc-illegal+) (= e +exc-breakpoint+)))

(defun horizon-deliver-exception (slot cpu)
  "deliver a real A64 guest fault on SLOT/CPU to the process entry point with ExceptionInfo in the
   process local region ([AMS] kern_exception_handlers.cpp) -> 1 or 0"
  (declare (type (unsigned-byte 32) slot) (type a64 cpu))
  (let ((entry (aref *k-entry* 0))
        (orig-sp (aref (a64-x cpu) 31))
        (e (a64-exc cpu)))
    (declare (type (unsigned-byte 64) entry orig-sp) (type (unsigned-byte 8) e))
    (if (and (horizon-guest-fault-p e)
             (= (aref *k-in-exc* slot) 0)
             (/= entry 0))
        (let* ((plr (info-local-region))
               (ctx (+ plr exc-local-info))
               (exc-sp (+ plr exc-local-sp))
               (pc (a64-pc cpu))
               (ebase (* slot 21)))
          (declare (type (unsigned-byte 64) plr ctx exc-sp pc) (type (unsigned-byte 32) ebase))
          (when (or (>= lib:*fmt-verbose* 2) (= *horizon-trace* 1))
            (say 0 "nx: [exc] thread " (udec (aref *k-id* slot))
                 " e=" (udec e)
                 " pc=" (hex pc 10)
                 " lr=" (hex (aref (a64-x cpu) 30) 10)
                 " sp=" (hex orig-sp 10)
                 " insn=" (hex (if (vm-mapped pc 4) (wr32 pc) 0) 8)))
          (dotimes (i 9) (ww64 (+ ctx (* 8 i)) (aref (a64-x cpu) i)))
          (dotimes (i 21) (setf (aref *k-exc-regs* (+ ebase i)) (aref (a64-x cpu) (+ i 9))))
          (ww64 (+ ctx exc-frame-lr) (aref (a64-x cpu) 30))
          (ww64 (+ ctx exc-frame-sp) orig-sp)
          (ww64 (+ ctx exc-frame-pc) pc)
          (ww32 (+ ctx exc-frame-pstate) (ash (a64-nzcv cpu) 28))
          (ww32 (+ ctx exc-frame-afsr0) 0)
          (ww32 (+ ctx exc-frame-afsr1) 0)
          (ww32 (+ ctx exc-frame-esr) 0)
          (ww64 (+ ctx exc-frame-far) pc)
          (setf (aref *k-in-exc* slot) 1
                (aref *k-exc-ctx* slot) ctx
                (aref (a64-x cpu) 0) exc-type-instruction-abort
                (aref (a64-x cpu) 1) ctx
                (aref (a64-x cpu) 31) exc-sp
                (a64-pc cpu) entry
                (a64-npc cpu) entry
                (a64-exc cpu) 0)
          1)
        0)))

(defun os-weak-call (cpu)
  "try a lock-free weak SVC for the running host thread's CPU -> 0 (not handled), 1 (done unlocked), 2 (strengthened).
   Called from REC-RUN-WEAK (host-mode A64) after verifying (= (a64-exc cpu) +exc-syscall+)."
  (declare (type a64 cpu))
  (let ((slot (host-sched-self)))
    (declare (type (unsigned-byte 32) slot))
    (if (and (< slot thread-max)
             (eq cpu (aref *k-cpu* slot)))
        (let ((w (sched-host-weak-one-at-call slot)))
          (declare (type (unsigned-byte 8) w))
          (when (= w 0)
            (setf (aref *k-weak-declined* slot) 1))
          w)
        0)))

(defun os-step (slot max)
  "run A64 or A32 code of SLOT up to an exception or MAX instructions -> how many (deterministic path)"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) max))
  (if (proc32-p)
      (k-arm-step slot max)
      (let ((cpu (aref *k-cpu* slot)))
        (k-sync-thread-stack slot cpu 1)
        (let ((n (os-run cpu (min max #xFFFFFFFF))))
        ;; a jump to 0 (a thread that returned from its entry) stops a64-run at once
        (when (and (= n 0) (= (a64-exc cpu) 0))
          (setf (a64-exc cpu) +exc-illegal+))
        (let ((e (a64-exc cpu)))
          (when (horizon-guest-fault-p e)
            (horizon-deliver-exception slot cpu)))
        n))))

(defun os-step-host (slot max)
  "run A64 or A32 code of SLOT in host mode up to an exception or MAX instructions -> how many.
   With :weak-locks, lock-free A64 SVCs run directly via SCHED-HOST-WEAK-ONE inside WITHOUT-LOCK
   and resume OS-RUN-HOST for the remaining budget (bounded by MAX <= quantum) without returning
   to SCHED-HOST-RUN or re-acquiring sched_lock."
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) max))
  (if (proc32-p)
      (k-arm-step slot max)
      (let ((cpu (aref *k-cpu* slot))
            (total 0))
        (declare (type a64 cpu) (type (unsigned-byte 64) total))
        (k-sync-thread-stack slot cpu 0)
        (loop
          (when (>= total max) (return total))
          (setf (aref *k-weak-declined* slot) 0)
          (let* ((rem (- max total))
                 (step-max (if (> rem #xFFFFFFFF) #xFFFFFFFF rem))
                 (n (os-run-host cpu step-max)))
            (declare (type (unsigned-byte 64) rem step-max) (type (unsigned-byte 32) n))
            (setq total (+ total n))
            ;; a weak call inside os-run-host/rec-run-weak that took the lock (STRONGLY) or returned
            ;; a stop code already counted itself in n; exit immediately so sched-host-run returns
            (when (sched-weak-held-p slot)
              (return total))
            ;; a jump to 0 (a thread that returned from its entry) stops a64-run at once
            (when (and (= n 0) (= (a64-exc cpu) 0))
              (setf (a64-exc cpu) +exc-illegal+))
            (let ((e (a64-exc cpu)))
              (declare (type (unsigned-byte 8) e))
              (cond
                ((= e +exc-syscall+)
                 (when (or (>= total max) (/= (aref *k-weak-declined* slot) 0))
                   (return total))
                 (let ((w (sched-host-weak-one-at-call slot)))
                   (declare (type (unsigned-byte 8) w))
                   (cond
                     ((= w 1)
                      (setq total (+ total 1))
                      (when (>= total max)
                        (return total)))
                     ((= w 2)
                      (return (+ total 1)))
                     (t
                      (setf (aref *k-weak-declined* slot) 1)
                      (return total)))))
                ((horizon-guest-fault-p e)
                 (horizon-deliver-exception slot cpu)
                 (return total))
                (t
                 (return total)))))))))

(defun os-fault-p (slot)
  (declare (type (unsigned-byte 32) slot))
  (if (proc32-p)
      (k-arm-fault-p slot)
      (let ((e (a64-exc (aref *k-cpu* slot))))
        (and (/= e 0) (/= e +exc-syscall+)))))

(defun os-set-result (slot result)
  "a wait ends with RESULT: in W0/R0, unless the SVC returns nothing (SleepThread)"
  (declare (type (unsigned-byte 32) slot result))
  (unless (= (aref *thr-wait* slot) wait-sleep)
    (k-set-reg slot 0 (wrap 64 result))
    (when (and (= *horizon-trace* 1) (/= result 0)) (svc-trace-late slot result)))
  nil)

(defun os-timeout (slot)
  "the deadline of the wait of SLOT has passed: TimedOut (a sleep ends)"
  (declare (type (unsigned-byte 32) slot))
  (let ((kind (aref *thr-wait* slot)))
    (cond ((= kind wait-sleep) (sched-wake slot rc-ok))
          ((or (= kind wait-sync) (= kind wait-reply))
           (k-set-reg slot 1 #xFFFFFFFF)
           (sched-wake slot rc-timed-out))
          ((= kind wait-request)
           (setf (aref *k-late* slot) 1)
           (request-resume slot))
          ;; a condition variable's waiter that waits for its mutex again: its owner's priority goes back
          ((= kind wait-lock)
           (sched-wake slot rc-timed-out)
           (mutex-unwait slot))
          (t (sched-wake slot rc-timed-out)))))

(defun thread-sole-ready-p (slot)
  "T when SLOT is the only bit set in *THR-READY-BITS* (no other runnable peer)"
  (declare (type (unsigned-byte 32) slot))
  (let ((w0 (aref *thr-ready-bits* 0))
        (w1 (aref *thr-ready-bits* 1))
        (w2 (aref *thr-ready-bits* 2))
        (w3 (aref *thr-ready-bits* 3))
        (sw (ash slot -6))
        (sb (ash 1 (logand slot 63))))
    (declare (type (unsigned-byte 64) w0 w1 w2 w3 sb) (type (unsigned-byte 32) sw))
    (cond ((= sw 0) (and (= (logand w0 (lognot sb)) 0) (= (logior w1 w2 w3) 0)))
          ((= sw 1) (and (= (logand w1 (lognot sb)) 0) (= (logior w0 w2 w3) 0)))
          ((= sw 2) (and (= (logand w2 (lognot sb)) 0) (= (logior w0 w1 w3) 0)))
          (t (and (= (logand w3 (lognot sb)) 0) (= (logior w0 w1 w2) 0))))))

(defun os-pick ()
  "the next core's best ready thread (see the header), or THREAD-MAX"
  (when (/= *thr-ready-dirty* 0) (sched-ready-bits-sync))
  (dotimes (k +cores+ thread-max)
    (let ((c (+ *k-turn* k)) (best thread-max))
      (declare (type (unsigned-byte 32) c best))
      (when (>= c +cores+) (setq c (- c +cores+)))
      (dotimes (word 4)
        (let ((bits (aref *thr-ready-bits* word)))
          (declare (type (unsigned-byte 64) bits))
          (loop while (/= bits 0) do
            (let ((i (+ (* word 64) (ctz 64 bits))))
              (declare (type (unsigned-byte 32) i))
              (setq bits (logand bits (- bits 1)))
              (if (/= (aref *thr-state* i) thread-ready)
                  (sched-ready-bit-clear i)
                  (when (and (logbitp c (aref *thr-mask* i))
                             (= (aref *k-suspended* i) 0)
                             (or (= best thread-max) (sched-runs-before i best)))
                    (setq best i)))))))
      (when (< best thread-max)
        (setf (aref *thr-core* best) c)
        (setq *k-turn* (if (= (+ c 1) +cores+) 0 (+ c 1)))
        (return-from os-pick best)))))

(defun os-exit-p () (= *k-exit* 1))

;; Horizon threads expect at most one guest thread executing per virtual core at any instant
;; (engines index per-core state via GetCurrentCoreNumber without cross-thread locking).
(defun os-host-core-limit () +cores+)

;;; ---- the trace of the SVCs (*HORIZON-TRACE*, --log 4) ----------------------------------------

;; the start of an SVC's line (DEFSVC, svc.lisp): the thread, the SVC's name, its address (os-call moved the pc
;; past it) and x30; DEFSVC writes each argument in after it, then svc-trace-result
(defun svc-trace-head (cpu n)
  (declare (type a64 cpu) (type (unsigned-byte 32) n) (ignorable cpu))
  (let* ((slot *thr-current*)
         (pc (if (proc32-p) (aref *k-svc-pc* slot) (wrap 64 (- (a64-pc cpu) 4)))))
    (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) pc))
    (host-write-string "svc: [trace] thread ")
    (host-write-udec (aref *k-id* slot))
    (host-write-string ", ")
    (svc-say-name n)
    (host-write-string " at ")
    (host-write-hex pc 10)
    (host-write-string ", lr ")
    (host-write-hex (k-lr slot) 10))
  nil)

(defun svc-trace-result (result)
  (declare (type (unsigned-byte 32) result))
  (say 0 " -> 0x" (hex result 5))
  nil)

;; a wait that ends with a result other than Success (os-set-result): the thread, the SVC that waited, its
;; address and lr. Its arguments are not in its registers any more
(defun svc-trace-late (slot result)
  (declare (type (unsigned-byte 32) slot result))
  (let* ((pc (if (proc32-p) (aref *k-svc-pc* slot) (wrap 64 (- (a64-pc (aref *k-cpu* slot)) 4))))
         (n (if (proc32-p) (k-arm-svc-num-at slot) (ldb (byte 16 5) (wr32 pc)))))
    (declare (type (unsigned-byte 64) pc) (type (unsigned-byte 32) n))
    (when (and (< n +hook-trap+) (= (svc-known-p n) 1))
      (host-write-string "svc: [trace] thread ")
      (host-write-udec (aref *k-id* slot))
      (host-write-string ", ")
      (svc-say-name n)
      (host-write-string " at ")
      (host-write-hex pc 10)
      (host-write-string ", lr ")
      (host-write-hex (k-lr slot) 10)
      (host-write-string ", its wait ends")
      (svc-trace-result result)))
  nil)

;;; ---- the thread SVCs -------------------------------------------------------------------------

;; svcCreateThread: a core of the process's (-2 its default), a priority it may use, then the thread.
;; On Switch 1 (+acid-magic+ = #x200), live threads past +thread-limit+ (96) answer LimitReached
;; ([SCARLETNX] thread.c / svc.c); a full slot table answers OutOfResource, and a full handle table OutOfHandles.
(defsvc create-thread
  (let ((core (if (= core-id -2) *npdm-core* core-id)))
    (declare (type (signed-byte 32) core))
    (cond ((or (< core 0) (>= core +cores+) (not (logbitp core *npdm-core-mask*))) rc-invalid-core-id)
          ((not (prio-ok priority)) rc-invalid-priority)
          ((and (= +acid-magic+ #x200) (>= (thread-live-count) +thread-limit+)) rc-thread-limit-reached)
          ((= (free-slot) thread-max) rc-out-of-resource)
          (t (let ((slot (thread-new func arg stack-bottom priority core)))
               (if (= slot thread-max)
                   rc-out-of-handles
                   (progn (setq out-handle (aref *k-handle* slot)) rc-ok)))))))

;; svcStartThread: a thread that was created and not started
(defsvc start-thread
  (let ((slot (thread-handle thread-handle)))
    (cond ((= slot thread-max) rc-invalid-handle)
          ((/= (aref *thr-state* slot) thread-created) rc-invalid-state)
          (t (thread-start slot) rc-ok))))

(defsvc exit-thread
  (thread-exit *thr-current*))

;; svcSleepThread: a timed sleep (> 0), or one of the three yields:
;; 0 yields to equal/higher-priority ready threads (*sched-switch* only),
;; while -1 and -2 also set *sched-yield-any* so host mode directly hands
;; off the virtual core to any parked ready waiter (including lower priority).
(defsvc sleep-thread
  (cond ((> ns 0) (sched-block *thr-current* wait-sleep 0 (ns-usec ns)))
        ((= ns 0)
         (unless (and (sched-host-mode-p) (= *thr-ready-dirty* 0) (thread-sole-ready-p *thr-current*))
           (setq *sched-switch* 1)))
        ((or (= ns -1) (= ns -2))
         (unless (and (sched-host-mode-p) (= *thr-ready-dirty* 0) (thread-sole-ready-p *thr-current*))
           (setq *sched-switch* 1 *sched-yield-any* 1)))))

(defsvc get-thread-priority
  (let ((slot (thread-handle thread-handle)))
    (if (= slot thread-max)
        rc-invalid-handle
        (progn (setq out-priority (aref *thr-prio* slot)) rc-ok))))

(defsvc set-thread-priority
  (let ((slot (thread-handle thread-handle)))
    (cond ((not (prio-ok priority)) rc-invalid-priority)
          ((= slot thread-max) rc-invalid-handle)
          (t (setf (aref *k-base-prio* slot) priority)
             (prio-restore slot)                   ; with the priorities of its mutexes' waiters
             (setq *sched-switch* 1)               ; the order of the ready threads may change
             rc-ok))))

;; svcGetCurrentProcessorNumber: the core that runs the caller (ScarletNX's
;; svc_GetCurrentProcessorNumber)
(defsvc get-current-processor-number
  (thread-current-core *thr-current*))

(defsvc get-thread-core-mask
  (let ((slot (thread-handle thread-handle)))
    (if (= slot thread-max)
        rc-invalid-handle
        (progn (setq out-core-id (aref *k-ideal* slot) out-affinity-mask (aref *thr-mask* slot)) rc-ok))))

;; svcSetThreadCoreMask: core -2 is the process's default core alone, -3
;; keeps the ideal core, -1 has none (ScarletNX's set_thread_core_mask)
(defsvc set-thread-core-mask
  (let ((core core-id) (mask affinity-mask) (r rc-ok))
    (declare (type (signed-byte 32) core) (type (unsigned-byte 64) mask) (type (unsigned-byte 32) r))
    (if (= core -2)
        (setq core *npdm-core* mask (ash 1 *npdm-core*))
        (cond ((/= (logior mask *npdm-core-mask*) *npdm-core-mask*) (setq r rc-invalid-core-id))
              ((= mask 0) (setq r rc-invalid-combination))
              ((and (>= core 0) (< core +cores+)) (unless (logbitp core mask) (setq r rc-invalid-combination)))
              ((and (/= core -3) (/= core -1)) (setq r rc-invalid-core-id))))
    (if (/= r rc-ok)
        r
        (let ((slot (thread-handle thread-handle)))
          (cond ((= slot thread-max) rc-invalid-handle)
                (t (when (= core -3) (setq core (aref *k-ideal* slot)))
                   (if (and (>= core 0) (not (logbitp core mask)))
                       rc-invalid-combination
                       (progn (setf (aref *k-ideal* slot) core (aref *thr-mask* slot) mask)
                              (cond ((>= core 0)
                                     (setf (aref *thr-core* slot) core))
                                    ((not (logbitp (aref *thr-core* slot) mask))
                                     (dotimes (c +cores+)
                                       (when (logbitp c mask)
                                         (setf (aref *thr-core* slot) c)
                                         (return)))))
                              (when (= (aref *thr-state* slot) thread-ready)
                                (sched-signal slot))
                              (setq *sched-switch* 1)
                              rc-ok))))))))

;; another kind's object, its handle closed: the area of that kind defines
;; it again (src/os/horizon/ipc/object.lisp, a session)
(declaim (notinline handle-closed das-unref debug-unref cproc-unref))
(defun handle-closed (kind index)
  (declare (type (unsigned-byte 32) kind index) (ignorable kind index))
  nil)
(defun das-unref (slot)
  (declare (type (unsigned-byte 32) slot) (ignorable slot))
  nil)
(defun debug-unref (slot)
  (declare (type (unsigned-byte 32) slot) (ignorable slot))
  nil)
(defun cproc-unref (slot)
  (declare (type (unsigned-byte 32) slot) (ignorable slot))
  nil)

(defun handle-close (h)
  "close handle H -> the result. A thread that exited is forgotten with its
   last handle; another kind's object goes to handle-closed"
  (declare (type (unsigned-byte 32) h))
  (let ((i (if (= h +pseudo-thread+) handle-max (handle-index h))))
    (if (= i handle-max)
        rc-invalid-handle
        (let ((slot (aref *h-slot* i)) (kind (aref *h-kind* i)))
          (setf (aref *h-used* i) 0)
          (cond ((or (= kind handle-event) (= kind handle-wevent)) (event-unref slot))
                ((= kind handle-tmem) (tmem-unref slot))
                ((= kind handle-codemem) (codemem-unref slot))
                ((= kind handle-shmem) (shm-unref slot))
                ((= kind handle-das) (das-unref slot))
                ((= kind handle-debug) (debug-unref slot))
                ((= kind handle-child-proc) (cproc-unref slot))
                ((or (= kind handle-server-session) (= kind handle-client-session)
                     (= kind handle-light-server-session) (= kind handle-light-client-session))
                 (ksess-close kind slot))
                ((or (= kind handle-server-port) (= kind handle-client-port))
                 (kport-close kind slot))
                ((/= kind handle-thread) (handle-closed kind slot))
                ((= (aref *thr-state* slot) thread-zombie) (setf (aref *thr-state* slot) thread-free))
                (t (setf (aref *k-closed* slot) 1)))
          rc-ok))))

;; svcCloseHandle
(defsvc close-handle
  (handle-close handle))

;; A console's loader goes on after its program, so what the program left open stays open there: a file would stay locked
(defsvc exit-process
  (when (and (/= *k-return* 0) (= (aref *k-svc-pc* *thr-current*) *k-return*) (> (handle-count) *k-loader-handles*))
    (say 0 "nx: the program returned to its loader with " (udec (- (handle-count) *k-loader-handles*)) " handles open"))
  (setq *k-exit* 1)
  (sched-kill-all))

;; svcGetThreadId (ScarletNX's svc_GetThreadId): the id of the thread that the handle names, the pseudo-handle
;; 0xFFFF8000 the caller; another handle is InvalidHandle
(defsvc get-thread-id
  (let ((slot (thread-handle thread-handle)))
    (if (= slot thread-max)
        rc-invalid-handle
        (progn (setq out-thread-id (aref *k-id* slot)) rc-ok))))

;; sync active MapProcessMemory views (dst -> src) on cache flush; weak default (codemem.lisp overrides)
(declaim (notinline pm-view-sync))
(defun pm-view-sync (addr size)
  (declare (type (unsigned-byte 64) addr size) (ignore addr size))
  0)

;; svcFlushEntireDataCache and svcFlushDataCache: sync any active MapProcessMemory views and mark stale JIT blocks
(defsvc flush-entire-data-cache
  (when (= (pm-view-sync 0 0) 1) (os-code-gone 0 0))
  nil)

(defsvc flush-data-cache
  (when (= (pm-view-sync address size) 1) (os-code-gone address size))
  (hook-restore address size)
  rc-ok)

;; svcInvalidateProcessDataCache, svcStoreProcessDataCache and svcFlushProcessDataCache: the same, with no check of
;; the handle or the range, as ScarletNX's
(defsvc invalidate-process-data-cache rc-ok)

(defsvc store-process-data-cache
  (when (= (pm-view-sync address size) 1) (os-code-gone address size))
  rc-ok)

(defsvc flush-process-data-cache
  (when (= (pm-view-sync address size) 1) (os-code-gone address size))
  (hook-restore address size)
  rc-ok)

;; svcKernelDebug and svcChangeKernelTraceState: nothing, as ScarletNX's (a retail kernel does nothing either)
(defsvc kernel-debug nil)

(defsvc change-kernel-trace-state nil)

;; svcSynchronizePreemptionState (ScarletNX's core_synchronize): the interrupt flag in the caller's TLS (0x102, a
;; halfword), which the SDK found set, is 0 again
(defsvc synchronize-preemption-state
  (let ((tls (aref *k-tls* *thr-current*)))
    (declare (type (unsigned-byte 64) tls))
    (unless (= tls 0) (ww8 (+ tls +tls-interrupt-flag+) 0) (ww8 (+ tls +tls-interrupt-flag+ 1) 0))))

;;; ---- the pause of a thread -------------------------------------------------------------------
;;;
;;; As ScarletNX's svc.c (set_thread_activity, pause_point, pause_settle_nl, get_thread_context): SetThreadActivity 1
;;; pauses a thread, and returns once the thread runs no guest code; 0 lets it go on. In the deterministic mode a
;;; thread that is not the caller runs no guest code: the pick does not take a paused one, which stays where its last
;;; slice left it (ScarletNX's pause at a poll, or on the way out of its SVC). In the host mode a paused thread that
;;; runs guest code goes on to its next SVC, and waits there before it (wait-pause); the caller waits for that
;;; (wait-settle). A thread that waits inside an SVC is paused as it is.

(defun thread-live-p (slot)
  "SLOT has started and has not exited"
  (declare (type (unsigned-byte 32) slot))
  (or (= (aref *thr-state* slot) thread-ready) (= (aref *thr-state* slot) thread-waiting)))

(defun thread-pause-done-p (slot)
  "SLOT, paused, runs no guest code: it waits, or this is the deterministic mode"
  (declare (type (unsigned-byte 32) slot))
  (or (not (sched-host-mode-p)) (/= (aref *thr-state* slot) thread-ready)))

(defconstant +context-size+ #x320)

(defun thread-context (slot out)
  "GetThreadContext3's ThreadContext of thread SLOT at OUT (x0-x28, fp, lr and sp at 0, pc at 0x100, pstate at
   0x108, V0-V31 at 0x110, fpcr and fpsr at 0x310, tpidr at 0x318) -> the result: InvalidState unless SLOT is
   paused or has exited. One that has exited is zeros. One that waits inside an SVC has its callee-saved registers
   only (x19-x28, fp, lr, sp, V8-V15), and the SVC as its pc; one paused before its SVC has the SVC as its pc, and
   one paused anywhere else its own pc"
  (declare (type (unsigned-byte 32) slot) (type (unsigned-byte 64) out))
  (let ((state (aref *thr-state* slot)))
    (declare (type (unsigned-byte 8) state))
    (if (and (/= state thread-zombie) (or (not (thread-live-p slot)) (= (aref *k-suspended* slot) 0)))
        rc-invalid-state
        (let* ((cpu (aref *k-cpu* slot)) (w (aref *thr-wait* slot))
               (inside (and (= state thread-waiting) (/= w wait-pause))))
          (declare (type (unsigned-byte 8) w))
          (dotimes (i (ash +context-size+ -3)) (ww64 (+ out (* 8 i)) 0))
          (unless (= state thread-zombie)
            ;; started and not run yet: the registers it starts with
            (when (= (aref *thr-fresh* slot) 1)
              (setf (aref *thr-fresh* slot) 0)
              (os-setup slot))
            (if (proc32-p)
                (k-arm-context slot out inside w)
                (progn
                  (dotimes (i 32)
                    (when (or (not inside) (>= i 19)) (ww64 (+ out (* 8 i)) (aref (a64-x cpu) i)))
                    (when (or (not inside) (and (>= i 8) (< i 16)))
                      (let ((v (aref (a64-v cpu) i)))
                        (ww64 (+ out #x110 (* 16 i)) (ldb (byte 64 0) v))
                        (ww64 (+ out #x118 (* 16 i)) (ldb (byte 64 64) v)))))
                  ;; os-call moved the pc past the SVC; a parked request's and a pause's is on it already
                  (ww64 (+ out #x100) (if (and inside (/= w wait-request)) (wrap 64 (- (a64-pc cpu) 4)) (a64-pc cpu)))
                  (ww32 (+ out #x108) (ash (a64-nzcv cpu) 28))
                  (ww32 (+ out #x310) (a64-fpcr cpu))
                  (ww32 (+ out #x314) (a64-fpsr cpu))
                  (ww64 (+ out #x318) (a64-tpidr cpu)))))
          rc-ok))))

(defun thread-settled (slot)
  "thread SLOT paused or resumed: each SetThreadActivity or GetThreadContext3 that waits for it has its answer"
  (declare (type (unsigned-byte 32) slot))
  (dotimes (i thread-max)
    (when (and (= (aref *thr-state* i) thread-waiting) (= (aref *thr-wait* i) wait-settle)
               (= (aref *thr-wobj* i) slot))
      (sched-wake i (if (= (aref *thr-warg0* i) 1) (thread-context slot (aref *thr-warg1* i)) rc-ok))))
  nil)

;; svcSetThreadActivity: 0 lets a paused thread go on, 1 pauses it. Not the caller (Busy); InvalidState for a thread
;; not started or exited, or one already so
(defsvc set-thread-activity
  (let ((slot (thread-handle thread-handle)))
    (declare (type (unsigned-byte 32) slot))
    (cond ((> thread-activity 1) rc-invalid-enum-value)
          ((= slot thread-max) rc-invalid-handle)
          ((= slot *thr-current*) rc-busy)
          ((or (not (thread-live-p slot)) (= (aref *k-suspended* slot) thread-activity)) rc-invalid-state)
          ((= thread-activity 0)
           (setf (aref *k-suspended* slot) 0)
           (when (and (= (aref *thr-state* slot) thread-waiting) (= (aref *thr-wait* slot) wait-pause))
             (sched-resume slot))
           (thread-settled slot)
           (when (< (aref *thr-prio* slot) (aref *thr-prio* *thr-current*)) (setq *sched-switch* 1))
           rc-ok)
          (t
           (setf (aref *k-suspended* slot) 1)
           (unless (thread-pause-done-p slot) (sched-block *thr-current* wait-settle slot 0))
           rc-ok))))

;; svcGetThreadContext3: the context of a paused thread (thread-context), into 0x320 bytes that must be mapped
;; (InvalidPointer); not the caller's (Busy). In the host mode a pause that has not taken hold yet is waited for
(defsvc get-thread-context3
  (let ((slot (thread-handle thread-handle)))
    (declare (type (unsigned-byte 32) slot))
    (cond ((= slot thread-max) rc-invalid-handle)
          ((= slot *thr-current*) rc-busy)
          ((not (vm-mapped out-context +context-size+)) rc-invalid-pointer)
          ((and (= (aref *k-suspended* slot) 1) (thread-live-p slot) (not (thread-pause-done-p slot)))
           (sched-block *thr-current* wait-settle slot 0)
           (setf (aref *thr-warg0* *thr-current*) 1 (aref *thr-warg1* *thr-current*) out-context)
           rc-ok)
          (t (thread-context slot out-context)))))

;; CNTPCT_EL0 and CNTVCT_EL0: the virtual clock at the counter's rate. On the
;; deterministic scheduler a sleep jumps that clock to its deadline, and the
;; host's counter does not move, so a count of a sleep must come from it. On
;; host threads the virtual clock is the host's, and so is the counter
(defun a64-counter (cpu)
  "the system counter: the host's on host threads, else the virtual clock's"
  (declare (type a64 cpu) (ignore cpu))
  (if (sched-host-mode-p) (host-a64-counter +a64-cntfrq+) (clock-ticks +a64-cntfrq+)))

(defconstant +time-deterministic-epoch+ 1767225600) ; 2026-01-01 00:00:00 UTC

;; the host's clock (src/sys/ps3/lv2/hosts.lisp has it; clock 1 is the epoch's microseconds)
(defhost host-time-usec ((clock u32)) u64 0)

;; svcGetSystemTick: CNTPCT_EL0, the system counter at 19.2 MHz (ScarletNX's guest_ticks)
(defsvc get-system-tick
  (a64-counter cpu))

;; the trace of an svcBreak (*HORIZON-TRACE*, --log 4), notices too, before the process ends: the thread, the
;; SVC's address and the return address (x30), the reason, the info's address and size, then the registers
;; (sp and x0 to x29), the pc (the SVC's address) and the lr (x30 less 4) in their symbol function, then the
;; 64 bytes at the info's address, as far as they are mapped, read at the call (the info may be a stack
;; frame's), 16 to a line, in the guest's order
(defun break-trace (cpu reason info size)
  (declare (type a64 cpu) (type (unsigned-byte 64) reason info size))
  (when (= *horizon-trace* 1)
    (if (proc32-p)
        (k-arm-break-trace *thr-current* reason info size)
        (let ((n (vm-readable-len info 64)))
          (declare (type (unsigned-byte 64) n))
          (say 0 "nx: [trace] thread " (udec (aref *k-id* *thr-current*)) ", svcBreak at " (hex (wrap 64 (- (a64-pc cpu) 4)) 10)
               ", lr " (hex (aref (a64-x cpu) 30) 10) ", reason " (hex reason 8) ", info " (hex info 10)
               ", size " (hex size 8) ", 0x" (hex n 2) " bytes readable")
          (host-write-string "nx: [trace]   regs sp ")
          (host-write-hex (aref (a64-x cpu) 31) 16)
          (dotimes (i 30)
            (host-write-string " x")
            (host-write-udec i)
            (host-write-string " ")
            (host-write-hex (aref (a64-x cpu) i) 16))
          (host-newline)
          (host-write-string "nx: [trace]   pc in ")
          (say-symbol-at (wrap 64 (- (a64-pc cpu) 4)))
          (host-newline)
          (host-write-string "nx: [trace]   lr in ")
          (say-symbol-at (wrap 64 (- (aref (a64-x cpu) 30) 4)))
          (host-newline)
          (dotimes (row (ash (+ n 15) -4))
            (host-write-string "nx: [trace]   +")
            (host-write-hex (* row 16) 2)
            (host-write-string ":")
            (dotimes (i (min 16 (- n (* row 16))))
              (when (= (logand i 3) 0) (host-write-string " "))
              (host-write-hex (wr8 (+ info (* row 16) i)) 2))
            (host-newline)))))
  nil)

;; svcBreak (ScarletNX's svc_break): a reason with bit 31 set is a notice, and the call returns. Any other ends the
;; process, as the console does with no debugger: the log names the reason, the info and its size, and the info's
;; text when it is ASCII (4 bytes or more, 0x400 at most, as far as it is mapped)
(defsvc break
  (break-trace cpu break-reason arg size)
  (when (= (logand break-reason #x80000000) 0)
    (let* ((n (if (and (> size 0) (<= size #x400)) (vm-readable-len arg size) 0)) (len 0))
      (declare (type (unsigned-byte 64) n len))
      (loop while (and (< len n) (>= (wr8 (+ arg len)) 32) (< (wr8 (+ arg len)) 127)) do (setq len (+ len 1)))
      (say 0 "nx: svcBreak, reason " (hex break-reason 8) ", info " (hex arg 10) ", " (udec size) " bytes")
      (unless (proc32-p)
        (let ((pc (wrap 64 (- (a64-pc cpu) 4)))
              (lr (aref (a64-x cpu) 30)))
          (declare (type (unsigned-byte 64) pc lr))
          (host-write-string "nx:   thread ")
          (host-write-udec (aref *k-id* *thr-current*))
          (host-write-string ", pc ")
          (host-write-hex pc 10)
          (host-write-string " (")
          (say-symbol-at pc)
          (host-write-string "), lr ")
          (host-write-hex lr 10)
          (host-write-string " (")
          (say-symbol-at (wrap 64 (- lr 4)))
          (host-write-string ")")
          (host-newline)))
      (when (and (>= len 4) (or (= len n) (= (wr8 (+ arg len)) 0)))
        (let* ((top *stage-top*) (buf (stage-alloc (wrap 32 len))))
          (declare (type (unsigned-byte 64) top buf))
          (when (/= buf 0)
            (dotimes (i len) (mem-write 8 (+ buf i) (wr8 (+ arg i))))
            (say 0 "nx:   info: " (text buf (wrap 32 len))))
          (setq *stage-top* top))))
    (setq *k-exit* 1)
    (sched-kill-all)))

;; UNVERIFIED: svcReturnFromException(0) restores ExceptionContext when returning from a delivered userland exception.
;; With no exception handler (or non-zero result), the console ends the process (ScarletNX's svc_ReturnFromException).
(defsvc return-from-exception
  (if (and (= (aref *k-in-exc* *thr-current*) 1) (= result 0))
      (let ((ctx (aref *k-exc-ctx* *thr-current*))
            (ebase (* *thr-current* 21)))
        (declare (type (unsigned-byte 64) ctx) (type (unsigned-byte 32) ebase))
        (dotimes (i 9) (setf (aref (a64-x cpu) i) (wr64 (+ ctx (* 8 i)))))
        (dotimes (i 21) (setf (aref (a64-x cpu) (+ i 9)) (aref *k-exc-regs* (+ ebase i))))
        (setf (aref (a64-x cpu) 30) (wr64 (+ ctx exc-frame-lr))
              (aref (a64-x cpu) 31) (wr64 (+ ctx exc-frame-sp))
              (a64-pc cpu) (wr64 (+ ctx exc-frame-pc))
              (a64-npc cpu) (wr64 (+ ctx exc-frame-pc))
              (a64-nzcv cpu) (bit-field (wr32 (+ ctx exc-frame-pstate)) 28 4)
              (aref *k-in-exc* *thr-current*) 0
              (aref *k-exc-ctx* *thr-current*) 0))
      (progn
        (when (= (aref *k-in-exc* *thr-current*) 1)
          (let* ((ctx (aref *k-exc-ctx* *thr-current*))
                 (fpc (wr64 (+ ctx exc-frame-pc)))
                 (flr (wr64 (+ ctx exc-frame-lr)))
                 (fx0 (wr64 ctx)))
            (declare (type (unsigned-byte 64) ctx fpc flr fx0))
            (host-write-string "nx: unhandled exception at pc ") (host-write-hex fpc 10) (say-module-at fpc)
            (host-write-string ", lr ") (host-write-hex flr 10) (say-module-at flr)
            (host-write-string ", x0 ") (host-write-hex fx0 16)
            (when (>= (vm-readable-len fpc 4) 4)
              (host-write-string ", insn ") (host-write-hex (wr32 fpc) 8))
            (host-newline)))
        (say 0 "nx: ReturnFromException " (hex result 8) " with no exception handler: the process ends")
        (setq *k-exit* 1)
        (sched-kill-all))))
