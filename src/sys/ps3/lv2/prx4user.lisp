;;;; prx4user.lisp - sysPrxForUser: TLS, lwmutex, threads, process, time, libc bits.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; sysPrxForUser is the user-space half of LV2 that every PPU executable
;;;; imports. Its functions run in the caller's thread and enter the kernel
;;;; (the DEFLV2 bodies of lv2.lisp) where the real library makes a syscall.

;;; ---- TLS -------------------------------------------------------------------------
;;;; A thread's TLS block: a 0x30-byte system area, then the TLS image
;;;; (PT_TLS file bytes), then zeros up to the PT_TLS memory size. r13 points
;;;; 0x7000 bytes past the start of the image. Blocks come from one 256 KiB
;;;; area (up to 64 of them) or, beyond it, from the HLE arena.

(in-package :sys.ps3.lv2)

(defconstant tls-system-area #x30)
(defconstant tls-r13-bias #x7000)
(defconstant tls-area-size #x40000)

(declaim (type (unsigned-byte 32) *tls-image* *tls-file* *tls-zero* *tls-size* *tls-area* *tls-max*)
         (type (simple-array (unsigned-byte 8) (64)) *tls-map*))
(defparameter *tls-image* 0)   ; guest address of the TLS image
(defparameter *tls-file* 0)    ; bytes of the image
(defparameter *tls-zero* 0)    ; zero-filled bytes after it
(defparameter *tls-size* 0)    ; bytes per thread, system area included
(defparameter *tls-area* 0)    ; first block of the area
(defparameter *tls-max* 0)     ; blocks in the area
(defparameter *tls-map* (make-array 64 :element-type '(unsigned-byte 8) :initial-element 0))

(defun tls-reset ()
  (setq *tls-image* 0 *tls-file* 0 *tls-zero* 0 *tls-size* 0 *tls-area* 0 *tls-max* 0)
  (dotimes (i 64) (setf (aref *tls-map* i) 0)))

(defun tls-alloc ()
  "a fresh TLS block for a thread: -> the address of its system area"
  (let ((addr 0))
    (declare (type (unsigned-byte 32) addr))
    (dotimes (i *tls-max*)
      (when (and (= addr 0) (= (aref *tls-map* i) 0))
        (setf (aref *tls-map* i) 1)
        (setq addr (+ *tls-area* (* i *tls-size*)))))
    (when (= addr 0)
      (setq addr (hle-alloc *tls-size* 16)))
    (when (/= addr 0)
      (guest-fill addr tls-system-area 0)
      (guest-copy (+ addr tls-system-area) *tls-image* *tls-file*)
      (guest-fill (+ addr tls-system-area *tls-file*) *tls-zero* 0))
    addr))

(defun tls-r13 (block)
  (declare (type (unsigned-byte 32) block))
  (if (= block 0) 0 (+ block tls-system-area tls-r13-bias)))

(defun tls-free (r13)
  "give back the TLS block of a thread whose r13 was R13"
  (declare (type (unsigned-byte 64) r13))
  (when (>= r13 (+ tls-system-area tls-r13-bias))
    (let ((block (- r13 tls-system-area tls-r13-bias)))
      (if (and (>= block *tls-area*) (> *tls-size* 0)
               (< (- block *tls-area*) (* *tls-max* *tls-size*))
               (= (mod (- block *tls-area*) *tls-size*) 0))
          (setf (aref *tls-map* (floor (- block *tls-area*) *tls-size*)) 0)
          (arena-free *sys-arena* (ldb (byte 32 0) block))))))

(defhle "sysPrxForUser" "sys_initialize_tls"
    ((main-thread-id u64) (tls-seg-addr u32) (tls-seg-size u32) (tls-mem-size u32))
  (:returns void)
  ;; a second call (r13 already set) does nothing
  (when (= (hle-gpr cpu 13) 0)
    (setq *tls-image* tls-seg-addr
          *tls-file* tls-seg-size
          *tls-zero* (wrap 32 (- tls-mem-size tls-seg-size))
          *tls-size* (+ tls-mem-size tls-system-area))
    (setq *tls-area* (hle-alloc tls-area-size #x10000))
    (setq *tls-max* (if (= *tls-area* 0) 0 (min 64 (floor tls-area-size *tls-size*))))
    (setf (hle-gpr cpu 13) (tls-r13 (tls-alloc)))
    ;; TODO: the atexit lwmutex and the SPU printf callbacks
    nil))

(defhle-todo "sysPrxForUser" "__tls_get_addr")

;;; ---- time and process ---------------------------------------------------------------

(defhle "sysPrxForUser" "sys_time_get_system_time" ()
  (:returns u64)
  (clock-now))

;; the game's C library ran its atexit handlers before calling this; the
;; scheduler ends every thread when it sees the process stop
(defhle "sysPrxForUser" "sys_process_exit" ((status s32))
  (:returns void)
  (hle-process-exit status))

(defhle "sysPrxForUser" "sys_process_is_stack" ((p u32))
  (if (= (ash p -28) #xD) 1 0))

;; Handlers around an exitspawn (a process replacing itself with another
;; executable). Spawning is not supported, so there is nothing to run them
;; for: registering one does nothing.
(defhle "sysPrxForUser" "_sys_process_atexitspawn" ()
  (:returns void)
  nil)

(defhle "sysPrxForUser" "_sys_process_at_Exitspawn" ()
  (:returns void)
  nil)

(defhle "sysPrxForUser" "sys_prx_exitspawn_with_level" ()
  (:returns void)
  nil)

;; exitspawn ends this process; the executable it names is not started
(defun hle-exitspawn ()
  (host-write-string "hle: exitspawn: another executable is not supported, the process exits")
  (host-newline)
  (hle-process-exit 0))

(defhle "sysPrxForUser" "sys_game_process_exitspawn"
    ((path u32) (argv u32) (envp u32) (data u32) (size u32) (prio u32) (flags u64))
  (:returns void)
  (hle-exitspawn))

(defhle "sysPrxForUser" "sys_game_process_exitspawn2"
    ((path u32) (argv u32) (envp u32) (data u32) (size u32) (prio u32) (flags u64))
  (:returns void)
  (hle-exitspawn))

(defhle-todo "sysPrxForUser" "sys_process_spawn")

;;; ---- lwmutex -------------------------------------------------------------------------
;;;; The 24-byte sys_lwmutex_t (sync.lisp) lives in guest memory; an
;;;; uncontended lock never enters the kernel. A contended one waits on the
;;;; kernel object named by sleep_queue, counted in the waiter field; the
;;;; last unlock hands the lwmutex to the first waiter (LWMUTEX-PASS).
;;;;
;;;; So lock, trylock and unlock are (:lock :weak) (abi.lisp): on host threads,
;;;; in a build that weakens the machine lock, they run without it, changing
;;;; owner and waiter by compare-and-swap (sync.lisp, lwmutex-swap), and take
;;;; it (STRONGLY) only to sleep or to hand the lwmutex over. The calling
;;;; thread is PPU-THREAD-SELF-ID there, not *THR-CURRENT*, the lock holder's.

(defhle "sysPrxForUser" "sys_lwmutex_create" ((lwmutex u32) (attr u32))
  (let ((recursive (guest-ref sys-lwmutex-attribute recursive attr))
        (protocol (guest-ref sys-lwmutex-attribute protocol attr)))
    (cond ((not (or (= recursive sys_sync_recursive) (= recursive sys_sync_not_recursive))) cell_einval)
          ((not (or (= protocol sys_sync_fifo) (= protocol sys_sync_retry) (= protocol sys_sync_priority)))
           cell_einval)
          (t
           (let ((r (call-lv2 "_sys_lwmutex_create" cpu
                              (+ lwmutex (guest-offset sys-lwmutex sleep-queue))
                              protocol lwmutex #x80000001
                              (guest-ref sys-lwmutex-attribute name attr))))
             (when (= r cell_ok)
               (guest-set sys-lwmutex owner lwmutex lwmutex-free)
               (guest-set sys-lwmutex waiter lwmutex 0)
               (guest-set sys-lwmutex attribute lwmutex (logior recursive protocol))
               (guest-set sys-lwmutex recursive-count lwmutex 0))
             r)))))

(defun lwmutex-take-held (lwmutex owner tid)
  "thread TID asks for the lwmutex that OWNER holds -> CELL_OK when it is the
   owner and may lock again, CELL_EBUSY when another thread holds it, else an error"
  (declare (type (unsigned-byte 32) lwmutex owner tid))
  (cond ((= owner tid)
         (let ((count (guest-ref sys-lwmutex recursive-count lwmutex)))
           (cond ((not (logtest (guest-ref sys-lwmutex attribute lwmutex) sys_sync_recursive))
                  cell_edeadlk)
                 ((= count #xFFFFFFFF) cell_ekresource)
                 (t (guest-set sys-lwmutex recursive-count lwmutex (+ count 1)) cell_ok))))
        ((= owner lwmutex-dead) cell_einval)
        (t cell_ebusy)))

(defun lwmutex-take (cpu lwmutex)
  "-> CELL_OK when taken, CELL_EBUSY when another thread holds it, else an error"
  (declare (type ppu cpu) (type (unsigned-byte 32) lwmutex) (ignorable cpu))
  (let ((tid (ppu-thread-self-id)))
    (loop
      (let* ((word (mem-read 64 lwmutex)) (owner (lwmutex-word-owner word)))
        (cond ((/= owner lwmutex-free) (return (lwmutex-take-held lwmutex owner tid)))
              ((lwmutex-swap lwmutex word (lwmutex-word tid (lwmutex-word-waiter word)))
               (guest-set sys-lwmutex recursive-count lwmutex 1)
               (return cell_ok)))))))

(defhle "sysPrxForUser" "sys_lwmutex_lock" ((lwmutex u32) (timeout u64))
  (:lock :weak)
  (let ((r (lwmutex-take cpu lwmutex)))
    (if (= r cell_ebusy)
        ;; sleep until the owner hands it over (r3 is then CELL_OK) or the timeout
        (strongly (machine) (lwmutex-sleep *thr-current* lwmutex timeout 1 cell_ok))
        r)))

(defhle "sysPrxForUser" "sys_lwmutex_trylock" ((lwmutex u32))
  (:lock :weak)
  (lwmutex-take cpu lwmutex))

(defun lwmutex-release (lwmutex)
  "the owner gives the lwmutex up: free when no waiter is counted, else to
   the first waiter, which the kernel side finds (LWMUTEX-PASS)"
  (declare (type (unsigned-byte 32) lwmutex))
  (guest-set sys-lwmutex recursive-count lwmutex 0)
  (loop
    (let ((word (mem-read 64 lwmutex)))
      (cond ((> (lwmutex-word-waiter word) 0) (strongly (machine) (lwmutex-pass lwmutex)) (return))
            ((lwmutex-swap lwmutex word (lwmutex-word lwmutex-free 0)) (return))))))

(defhle "sysPrxForUser" "sys_lwmutex_unlock" ((lwmutex u32))
  (:lock :weak)
  (let ((count (guest-ref sys-lwmutex recursive-count lwmutex)))
    (cond ((/= (guest-ref sys-lwmutex owner lwmutex) (ppu-thread-self-id)) cell_eperm)
          ((> count 1) (guest-set sys-lwmutex recursive-count lwmutex (- count 1)) cell_ok)
          (t (lwmutex-release lwmutex) cell_ok))))

(defhle "sysPrxForUser" "sys_lwmutex_destroy" ((lwmutex u32))
  (let* ((word (mem-read 64 lwmutex)) (owner (lwmutex-word-owner word))
         (dead (lwmutex-word lwmutex-dead (lwmutex-word-waiter word))))
    (declare (type (unsigned-byte 64) dead))
    (cond ((= owner lwmutex-dead) cell_einval)
          ((/= owner lwmutex-free) cell_ebusy)
          ;; dead first, so that no locker takes it while the kernel object goes
          ((not (lwmutex-swap lwmutex word dead)) cell_ebusy)
          (t (let ((r (call-lv2 "_sys_lwmutex_destroy" cpu (guest-ref sys-lwmutex sleep-queue lwmutex))))
               (unless (= r cell_ok) (lwmutex-swap lwmutex dead word))
               r)))))

;;; ---- lwcond -------------------------------------------------------------------------
;;;; sys_lwcond_t (sync.lisp) names its lwmutex and its kernel lwcond. A
;;;; waiter gives the lwmutex up whatever its recursion count, sleeps on the
;;;; lwcond, and when signalled (or timed out) waits for the lwmutex again;
;;;; it returns owning it with the same count.

(define-guest-struct sys-lwcond-attribute (name u64))

(defhle "sysPrxForUser" "sys_lwcond_create" ((lwcond u32) (lwmutex u32) (attr u32))
  (let ((r (call-lv2 "_sys_lwcond_create" cpu lwcond (guest-ref sys-lwmutex sleep-queue lwmutex)
                     lwcond (guest-ref sys-lwcond-attribute name attr))))
    ;; the syscall wrote the id to the first word; the struct holds the lwmutex there
    (when (= r cell_ok)
      (guest-set sys-lwcond lwcond-queue lwcond (guest-ref sys-lwcond lwmutex lwcond))
      (guest-set sys-lwcond lwmutex lwcond lwmutex))
    r))

(defhle "sysPrxForUser" "sys_lwcond_destroy" ((lwcond u32))
  (let ((r (call-lv2 "_sys_lwcond_destroy" cpu (guest-ref sys-lwcond lwcond-queue lwcond))))
    (when (= r cell_ok) (guest-set sys-lwcond lwcond-queue lwcond lwmutex-dead))
    r))

(defhle "sysPrxForUser" "sys_lwcond_wait" ((lwcond u32) (timeout u64))
  (let ((lwmutex (guest-ref sys-lwcond lwmutex lwcond))
        (s (obj-find (guest-ref sys-lwcond lwcond-queue lwcond) obj-lwcond)))
    (cond ((= s obj-max) cell_esrch)
          ((/= (guest-ref sys-lwmutex owner lwmutex) (ppu-thread-current-id)) cell_eperm)
          (t (let ((count (guest-ref sys-lwmutex recursive-count lwmutex)))
               (lwmutex-release lwmutex)
               (sched-block *thr-current* wait-lwcond s timeout)
               (setf (aref *thr-warg0* *thr-current*) 1
                     (aref *thr-warg1* *thr-current*) count
                     (aref *thr-warg2* *thr-current*) cell_ok)
               cell_ok)))))

(defun lwcond-slot (lwcond)
  (declare (type (unsigned-byte 32) lwcond))
  (obj-find (guest-ref sys-lwcond lwcond-queue lwcond) obj-lwcond))

(defun lwcond-protocol (lwcond)
  "the wake-up order of the lwcond at LWCOND: its lwmutex's protocol"
  (declare (type (unsigned-byte 32) lwcond))
  (let ((p (logand (guest-ref sys-lwmutex attribute (guest-ref sys-lwcond lwmutex lwcond))
                   sys_sync_attr_protocol_mask)))
    (if (= p sys_sync_fifo) sys_sync_fifo sys_sync_priority)))

(defhle "sysPrxForUser" "sys_lwcond_signal" ((lwcond u32))
  (let ((s (lwcond-slot lwcond)))
    (if (= s obj-max)
        cell_esrch
        (let ((w (sched-waiter wait-lwcond s (lwcond-protocol lwcond))))
          (when (< w ppu-thread-max) (lwcond-requeue w))
          cell_ok))))

(defhle "sysPrxForUser" "sys_lwcond_signal_all" ((lwcond u32))
  (let ((s (lwcond-slot lwcond)))
    (if (= s obj-max)
        cell_esrch
        (loop
          (let ((w (sched-waiter wait-lwcond s (lwcond-protocol lwcond))))
            (when (= w ppu-thread-max) (return cell_ok))
            (lwcond-requeue w))))))

(defhle "sysPrxForUser" "sys_lwcond_signal_to" ((lwcond u32) (thread-id u64))
  (let ((s (lwcond-slot lwcond)) (w (ppu-thread-slot thread-id)))
    (cond ((= s obj-max) cell_esrch)
          ((and (< w ppu-thread-max) (= (aref *thr-state* w) thread-waiting)
                (= (aref *thr-wait* w) wait-lwcond) (= (aref *thr-wobj* w) s))
           (lwcond-requeue w)
           cell_ok)
          (t cell_eperm))))

;;; ---- spinlocks: a word holding 0 when free, the owner's thread id when held -------

(defhle "sysPrxForUser" "sys_spinlock_initialize" ((lock u32))
  (:returns void)
  (mem-write 32 lock 0))

(defhle "sysPrxForUser" "sys_spinlock_trylock" ((lock u32))
  (if (= (mem-read 32 lock) 0)
      (progn (mem-write 32 lock (ppu-thread-current-id)) cell_ok)
      cell_ebusy))

(defhle "sysPrxForUser" "sys_spinlock_lock" ((lock u32))
  (:returns void)
  (if (= (mem-read 32 lock) 0)
      (mem-write 32 lock (ppu-thread-current-id))
      ;; held: give the slice up and call this again (the thunk) when scheduled
      (setf (ppu-npc cpu) (ppu-pc cpu) *sched-switch* 1)))

(defhle "sysPrxForUser" "sys_spinlock_unlock" ((lock u32))
  (:returns void)
  (mem-write 32 lock 0))

;;; ---- PPU threads ------------------------------------------------------------------------

(declaim (type (unsigned-byte 32) *prx-scratch*)
         (type (simple-array (unsigned-byte 32) (8)) *ppu-atexit*))
(defparameter *prx-scratch* 0)   ; 16 bytes of HLE memory for syscall arguments
(defparameter *ppu-atexit* (make-array 8 :element-type '(unsigned-byte 32) :initial-element 0))

(defun prx-scratch ()
  (when (= *prx-scratch* 0) (setq *prx-scratch* (hle-alloc 16 16)))
  *prx-scratch*)

(defun prx-thread-reset ()
  (setq *prx-scratch* 0)
  (dotimes (i 8) (setf (aref *ppu-atexit* i) 0)))

(defhle "sysPrxForUser" "sys_ppu_thread_create"
    ((thread-id u32) (entry u32) (arg u64) (prio s32) (stacksize u32) (flags u64) (threadname u32))
  (let ((param (prx-scratch))
        (tls (tls-alloc)))
    (if (= tls 0)
        cell_enomem
        (progn
          (guest-set ppu-thread-param entry param entry)
          (guest-set ppu-thread-param tls param (tls-r13 tls))
          (let ((r (call-lv2 "_sys_ppu_thread_create" cpu thread-id param arg 0 prio stacksize flags threadname)))
            (cond ((/= r cell_ok) (tls-free (tls-r13 tls)) r)
                  ((logtest flags sys_ppu_thread_create_interrupt) cell_ok)
                  (t (call-lv2 "sys_ppu_thread_start" cpu (mem-read 64 thread-id)))))))))

(defhle "sysPrxForUser" "sys_ppu_thread_get_id" ((thread-id u32))
  (:lock :weak)
  (if (= thread-id 0)
      cell_efault
      (progn (mem-write 64 thread-id (ppu-thread-self-id)) cell_ok)))

;; Runs the registered atexit functions, each through a tail call that
;; returns to this function's thunk (*THR-ATEXIT* of the thread: 0 on the
;; first entry, then 1 + the next table index to look at), then frees the
;; TLS and exits with the value of the first entry. A thread's entry
;; function returns here too.
(defhle "sysPrxForUser" "sys_ppu_thread_exit" ((val u64))
  (:returns void)
  (let ((slot *thr-current*))
    (when (= (aref *thr-atexit* slot) 0)
      (setf (aref *thr-exit* slot) val (aref *thr-atexit* slot) 1))
    (let ((i (- (aref *thr-atexit* slot) 1)))
      (loop while (and (< i 8) (= (aref *ppu-atexit* i) 0)) do (setq i (+ i 1)))
      (if (< i 8)
          (progn
            (setf (aref *thr-atexit* slot) (+ i 2))
            (hle-tail-call cpu (aref *ppu-atexit* i)
                           (hle-thunk-address (hle-index "sysPrxForUser" "sys_ppu_thread_exit"))))
          (progn
            (tls-free (hle-gpr cpu 13))
            (call-lv2 "_sys_ppu_thread_exit" cpu (aref *thr-exit* slot)))))))

(defhle "sysPrxForUser" "sys_ppu_thread_register_atexit" ((func u32))
  (let ((free 8))
    (declare (type (unsigned-byte 32) free))
    (dotimes (i 8)
      (when (and (= free 8) (= (aref *ppu-atexit* i) 0)) (setq free i)))
    (cond ((dotimes (i 8 nil) (when (= (aref *ppu-atexit* i) func) (return t))) cell_eperm)
          ((= free 8) cell_enomem)
          (t (setf (aref *ppu-atexit* free) func) cell_ok))))

(defhle "sysPrxForUser" "sys_ppu_thread_unregister_atexit" ((func u32))
  (let ((found 8))
    (declare (type (unsigned-byte 32) found))
    (dotimes (i 8)
      (when (and (= found 8) (= (aref *ppu-atexit* i) func)) (setq found i)))
    (cond ((= found 8) cell_esrch)
          (t (setf (aref *ppu-atexit* found) 0) cell_ok))))

(defconstant sys_ppu_thread_once_init 0)
(defconstant sys_ppu_thread_done_init 1)

;; The first caller runs INIT (a tail call returning to its caller). The
;; control word says done before INIT has run: a thread calling meanwhile
;; does not wait for it (LV2 makes it wait on a mutex).
(defhle "sysPrxForUser" "sys_ppu_thread_once" ((once-ctrl u32) (init u32))
  (:returns void)
  (when (= (mem-read 32 once-ctrl) sys_ppu_thread_once_init)
    (mem-write 32 once-ctrl sys_ppu_thread_done_init)
    (hle-tail-call cpu init (ppu-lr cpu))))

;;; ---- libc pieces -------------------------------------------------------------------------

(defhle "sysPrxForUser" "_sys_memset" ((dst u32) (value s32) (size u32))
  (:returns u32)
  (guest-fill dst size (wrap 8 value))
  dst)

(defhle "sysPrxForUser" "_sys_memcpy" ((dst u32) (src u32) (size u32))
  (:returns u32)
  (guest-copy dst src size)
  dst)

(defhle "sysPrxForUser" "_sys_strlen" ((str u32))
  (:returns u32)
  (guest-strnlen str #xFFFFFFFF))

(defhle-todo "sysPrxForUser"
  "_sys_printf" "_sys_sprintf" "_sys_snprintf" "_sys_vsnprintf" "_sys_vsprintf"
  "_sys_malloc" "_sys_free" "_sys_memalign"
  "_sys_strcmp" "_sys_strncmp" "_sys_strcpy" "_sys_strncpy" "_sys_strcat"
  "sys_prx_stop_module" "sys_prx_unload_module"
  "sys_prx_register_library" "sys_prx_get_module_list")

;;; ---- random numbers -----------------------------------------------------------------
;;;; sys_get_random_number fills SIZE bytes, 4096 at most (CELL_EINVAL
;;;; past it: RPCS3's Modules/sysPrxForUser.cpp and sysPrxForUser.h,
;;;; RANDOM_NUMBER_MAX_SIZE [RPCS3], facts only), from LV2's generator.
;;;; There is no console here: the bytes are a SplitMix64 sequence
;;;; [SPLITMIX], its seed the guest's date at the first call, so that a
;;;; run on the deterministic scheduler gets the same bytes each time.
;;;; Said once.

(defconstant random-number-max-size 4096)

(declaim (type (unsigned-byte 64) *random-state*) (type (unsigned-byte 1) *random-seeded*))
(defparameter *random-state* 0)
(defparameter *random-seeded* 0)

(defun random-reset () (setq *random-state* 0 *random-seeded* 0))

(defun random-next ()
  "the next 64 bits of the sequence"
  (setq *random-state* (wrap 64 (+ *random-state* #x9E3779B97F4A7C15)))
  (let* ((z *random-state*)
         (z (wrap 64 (* (logxor z (ash z -30)) #xBF58476D1CE4E5B9)))
         (z (wrap 64 (* (logxor z (ash z -27)) #x94D049BB133111EB))))
    (declare (type (unsigned-byte 64) z))
    (logxor z (ash z -31))))

(defhle "sysPrxForUser" "sys_get_random_number" ((addr u32) (size u64))
  (cond ((> size random-number-max-size) cell_einval)
        (t (when (= *random-seeded* 0)
             (setq *random-seeded* 1 *random-state* (wrap 64 (+ *clock-epoch* (clock-now))))
             (lib:say 0 "lv2: sys_get_random_number answers a SplitMix64 sequence seeded with the guest's date "
                      (udec *random-state*) " us (no console's generator to read)"))
           (let ((word 0))
             (declare (type (unsigned-byte 64) word))
             (dotimes (i size)
               (when (= (logand i 7) 0) (setq word (random-next)))
               (mem-write 8 (+ addr i) (ldb (byte 8 0) (ash word (- (* 8 (logand i 7))))))))
           cell_ok)))

;;; ---- the heap functions ---------------------------------------------------------------------------
;;;; As RPCS3 has them (Modules/sys_heap.cpp [RPCS3], facts only): a heap is an id (1 to 1023) whose
;;;; creation's arguments past the name are not used; a block comes from the main region (here the
;;;; PRX arena, alloc.lisp, in 64 KiB granules), memalign's at an alignment of 64 KiB at least, and
;;;; free gives it back. No room answers 0, and is said.

(defconstant sys-heap-max 1024)
(declaim (type (simple-array (unsigned-byte 8) (1024)) *sys-heap-live*))
(defparameter *sys-heap-live* (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 0))

(defun sys-heap-reset () (dotimes (i sys-heap-max) (setf (aref *sys-heap-live* i) 0)))

(defhle "sysPrxForUser" "_sys_heap_create_heap" ((name u32) (arg2 u32) (arg3 u32) (arg4 u32))
  (:returns u32)
  (let ((id 0))
    (declare (type (unsigned-byte 32) id))
    (loop for i of-type (unsigned-byte 32) from 1 below sys-heap-max
          do (when (= (aref *sys-heap-live* i) 0) (setq id i) (return)))
    (if (= id 0)
        (lib:say 0 "lv2: _sys_heap_create_heap: all " (udec (- sys-heap-max 1)) " heap ids are in use; it answers 0")
        (setf (aref *sys-heap-live* id) 1))
    id))

(defhle "sysPrxForUser" "_sys_heap_delete_heap" ((heap u32))
  (when (< heap sys-heap-max) (setf (aref *sys-heap-live* heap) 0))
  cell_ok)

(defun sys-heap-block (heap size align)
  "SIZE bytes of the main region at ALIGN for heap HEAP -> the address, 0 (said) when there is no room"
  (declare (type (unsigned-byte 32) heap size align))
  (let ((a (arena-alloc *prx-arena* size align)))
    (when (= a 0)
      (lib:say 0 "lv2: a block of heap " (udec heap) ", " (udec size) " bytes at alignment " (udec align)
               ": the main region has no room (" (udec (arena-used-bytes *prx-arena*)) " bytes in use); it answers 0"))
    a))

(defhle "sysPrxForUser" "_sys_heap_malloc" ((heap u32) (size u32))
  (:returns u32)
  (sys-heap-block heap size #x10))

(defhle "sysPrxForUser" "_sys_heap_memalign" ((heap u32) (align u32) (size u32))
  (:returns u32)
  (sys-heap-block heap size (max align #x10000)))

(defhle "sysPrxForUser" "_sys_heap_free" ((heap u32) (addr u32))
  (when (= (arena-free *prx-arena* addr) 0)
    (lib:say 0 "lv2: _sys_heap_free of " (hex addr 8) " (heap " (udec heap) "): no block starts there; nothing is freed"))
  cell_ok)
