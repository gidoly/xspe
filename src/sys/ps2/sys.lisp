;;;; sys.lisp - the EE kernel's syscalls (HLE): numbers, arguments, results.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; KERN-SYSCALL is called when the R5900 stops on `syscall` (kern.lisp's
;;;; header has the conventions). Numbers as ps2sdk's syscallnr.h
;;;; [PS2SDK]; behaviour as Play!'s PS2OS.cpp [PLAY] (sc_*), cited per
;;;; group. Structures (ps2sdk kernel.h): ee_thread_t {status, func,
;;;; stack, stack_size, gp_reg, initial_priority, current_priority, attr,
;;;; option}, ee_thread_status_t (the same, then waitType, waitId,
;;;; wakeupCount), ee_sema_t {count, max_count, init_count, wait_threads,
;;;; attr, option}, SifDmaTransfer_t {src, dest, size, attr}.

(in-package :sys.ps2)

(defmacro arg (n) `(gpr32 ,(abi-reg-number 'mips-eabi64 (nth n (abi-args 'mips-eabi64 :int)))))
(defmacro peek32 (va) `(ram-read32 (ee-addr ,va)))
(defmacro poke32 (va v) `(ram-write32 (ee-addr ,va) (wrap 32 ,v)))

;; the OSD configuration GetOsdConfigParam answers ([PS2SDK2] osd_config.h's ConfigParam): bits 1-2 the screen type
;; (0 4:3, 1 full, 2 16:9: --video-aspect), bit 3 the video output (0 RGB, 1 component Y Cb/Cr: --osd-video, component
;; for --video-out auto, a console with an HDTV's cable); the rest 0 as before (the language bit 4 Japanese, the
;; first OSD's version). The console's region for rom0:ROMVER (--console-region): 0 the disc's, 1 to 5 Japan, USA,
;; Europe, Asia, China (iop.lisp's BOOT-REGION)
(declaim (type (unsigned-byte 8) *osd-screen* *osd-video* *console-region*))
(defparameter *osd-screen* 0)
(defparameter *osd-video* 1)
(defparameter *console-region* 0)

(defun osd-config-word ()
  (logior (ash *osd-screen* 1) (ash *osd-video* 3)))

(declaim (type (unsigned-byte 32) *vsync-flag* *vsync-csr* *boot-path* *boot-path-len*))
(defparameter *vsync-flag* 0)          ; SetVSyncFlag's pointers: 1 and CSR at each vertical blank
(defparameter *vsync-csr* 0)
(defparameter *boot-path* 0)           ; the executable's path (staging), argv[0]
(defparameter *boot-path-len* 0)
;; ExecPS2's arguments, kept for the next program's SetupThread (Play!'s m_currentArguments): their strings, each
;; with its 0, in staging; 0 of them until a program calls ExecPS2, when argv is the boot path alone
(declaim (type (unsigned-byte 32) *exec-args* *exec-argc* *exec-args-len*))
(defparameter *exec-args* 0)
(defparameter *exec-argc* 0)
(defparameter *exec-args-len* 0)
(defconstant +exec-args-max+ 1024)      ; the bytes of the strings kept; the arguments past them are not

;; SetSyscall's handlers: a syscall a game installed runs its function in place of the kernel's,
;; as a call, returning to a stub that comes back here. The table is in RAM at #x10000, one word
;; per number, where Play!'s is: libkernel finds the kernel's table by searching kernel memory
;; for the functions it installed (FindAddress), and patches it. The function runs with Status's
;; EXL set, as in the exception Play!'s handler runs it from [PLAY] (ERET clears it): no interrupt
;; is taken and no other thread runs until it returns, so the calls nest on one stack; Status
;; is given back as it was at the return
(defconstant +stub-custom-ret+ #x00001020)
(defconstant +custom-table+ #x00010000)
(declaim (type (simple-array (unsigned-byte 64) (16)) *custom-ra*)
         (type (simple-array (unsigned-byte 32) (16)) *custom-pc* *custom-sr*)
         (type (unsigned-byte 32) *custom-depth*))
(defparameter *custom-ra* (make-array 16 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *custom-pc* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *custom-sr* (make-array 16 :element-type '(unsigned-byte 32) :initial-element 0))
(defparameter *custom-depth* 0)

;; DECI2, the development kit's channel to a host debugger: Deci2Call's functions (ps2sdk deci2.h, deci2.c
;; [PS2SDK]) 1 open, 2 close, 3 reqsend, 4 poll, -5 exrecv, -6 exsend, -7 exreqsend, -8 exlock, -9 exunlock,
;; 16 kputs. A console has no host at the other end: a socket opens, and sending is refused with
;; DECI2_ERR_NOROUTE (-10), which libkernel's DECI2 output takes as a failed write (it waited for the send's
;; completion before); kputs's string goes to the run's log (--log 1), as KPUTCHAR's.
(defconstant +deci2-noroute+ -10)
(declaim (type (unsigned-byte 32) *deci2-sockets* *deci2-said*))
(defparameter *deci2-sockets* 0)        ; sockets opened: the next one's number
(defparameter *deci2-said* 0)           ; 1: a refused send was said (--log 1)

(defun deci2-call (fn args)
  "Deci2Call(FN, ARGS), ARGS the EE address of its arguments -> its result"
  (declare (type (unsigned-byte 32) fn args))
  (case fn
    (1 (setq *deci2-sockets* (+ *deci2-sockets* 1)) *deci2-sockets*)
    ((2 4 #xFFFFFFF8 #xFFFFFFF7) 0)
    ((3 #xFFFFFFFB #xFFFFFFFA #xFFFFFFF9)
     (when (and (= *deci2-said* 0) (>= *kern-log* 1))
       (setq *deci2-said* 1)
       (say 0 "kern: a DECI2 send: no host to take it, refused with -10 (said once)"))
     +deci2-noroute+)
    (16 (let ((s (ee-addr (peek32 args))))
          (unless (= s 0) (say 1 "tty: " (text s (cstr-len s 1024)))))
        0)
    (t (setq *kern-unknown* (+ *kern-unknown* 1))
       (say 0 "kern: Deci2Call function " (dec (sext 32 fn)) " has no HLE: it answers -1")
       -1)))

(defun say-syscall (n)
  (declare (type (signed-byte 32) n))
  (when (>= *kern-log* 2)
    (say 0 "sc " (dec n) " a0 " (hex (arg 0) 8) " a1 " (hex (arg 1) 8) " a2 " (hex (arg 2) 8)
         " pc " (hex (mips-pc *ee*) 8) " thread " (udec *cur*))))

(defun kern-todo (n)
  (declare (type (signed-byte 32) n))
  (setq *kern-todo* (+ *kern-todo* 1))
  (when (>= *kern-log* 1)
    (say 0 "kern: TODO syscall " (dec n) " at " (hex (mips-pc *ee*) 8)))
  nil)

;;; ---- threads (sc_CreateThread ... sc_EndOfHeap) ---------------------------------------------

(defun sc-create-thread (p)
  "CreateThread(ee_thread_t *) -> the id, a dormant thread"
  (declare (type (unsigned-byte 32) p))
  (let ((id (thr-alloc)))
    (if (= id 0)
        -1
        (progn
          (setf (aref *thr-status* id) 16 (aref *thr-entry* id) (peek32 (+ p 4))
                (aref *thr-stack* id) (peek32 (+ p 8)) (aref *thr-stack-size* id) (peek32 (+ p 12))
                (aref *thr-gp* id) (peek32 (+ p 16))
                (aref *thr-init-prio* id) (logand (peek32 (+ p 20)) 127)
                (aref *thr-prio* id) (logand (peek32 (+ p 20)) 127)
                (aref *thr-attr* id) (peek32 (+ p 28)) (aref *thr-option* id) (peek32 (+ p 32))
                (aref *thr-heap* id) (if (= *cur* 0) 0 (aref *thr-heap* *cur*))
                (aref *thr-wakeups* id) 0 (aref *thr-wait* id) 0)
          id))))

(defun thr-valid (id) (declare (type (unsigned-byte 32) id)) (and (> id 0) (< id +max-thr+) (/= (aref *thr-status* id) 0)))

(defun sc-refer-thread (id p)
  (declare (type (unsigned-byte 32) id p))
  (let ((t1 (if (= id 0) *cur* id)))
    (if (not (thr-valid t1))
        -1
        (progn
          (unless (= p 0)
            (poke32 p (aref *thr-status* t1)) (poke32 (+ p 4) (aref *thr-entry* t1))
            (poke32 (+ p 8) (aref *thr-stack* t1)) (poke32 (+ p 12) (aref *thr-stack-size* t1))
            (poke32 (+ p 16) (aref *thr-gp* t1)) (poke32 (+ p 20) (aref *thr-init-prio* t1))
            (poke32 (+ p 24) (aref *thr-prio* t1)) (poke32 (+ p 28) (aref *thr-attr* t1))
            (poke32 (+ p 32) (aref *thr-option* t1))
            (poke32 (+ p 36) (case (aref *thr-wait* t1) (1 1) (2 2) (t 0)))
            (poke32 (+ p 40) (aref *thr-wait-id* t1)) (poke32 (+ p 44) (aref *thr-wakeups* t1)))
          (aref *thr-status* t1)))))

(defun sc-setup-thread (gp stack size args)
  "SetupThread (RFU060): the main thread's stack (-1: the top of RAM less 4 KiB, Play!), argv at
   ARGS -> its stack pointer"
  (declare (type (unsigned-byte 32) gp stack size args) (ignore gp))
  (let* ((top (if (= stack #xFFFFFFFF) (- +ram-size+ 4096) (+ stack size))) (c (max 1 *cur*)))
    (setf (aref *thr-stack* c) (- top size) (aref *thr-stack-size* c) size)
    (unless (= args 0)
      (if (= *exec-argc* 0)
          ;; argc 1, argv[0] the boot path, argv[1] 0
          (let ((s (+ args 12)))
            (poke32 args 1) (poke32 (+ args 4) s) (poke32 (+ args 8) 0)
            (dotimes (i *boot-path-len*) (ram-write8 (ee-addr (+ s i)) (mem-read 8 (+ *boot-path* i))))
            (ram-write8 (ee-addr (+ s *boot-path-len*)) 0))
          ;; ExecPS2's: argc, argv[0..argc-1], argv[argc] 0, then the strings (Play!)
          (let ((s (+ args 8 (* 4 *exec-argc*))) (i 0))
            (declare (type (unsigned-byte 32) s i))
            (poke32 args *exec-argc*) (poke32 (+ args 4 (* 4 *exec-argc*)) 0)
            (dotimes (k *exec-argc*)
              (poke32 (+ args 4 (* 4 k)) (+ s i))
              (loop (let ((b (mem-read 8 (+ *exec-args* i))))
                      (ram-write8 (ee-addr (+ s i)) b)
                      (setq i (+ i 1))
                      (when (= b 0) (return))))))))
    (- top +stackres+)))

(defun sc-exec-ps2 (entry gp argc argv)
  "ExecPS2(entry, gp, argc, argv): the program in memory starts at ENTRY with GP, in the calling thread, as
   Play!'s sc_ExecPS2: the old program's INTC handlers removed, every interrupt masked; its arguments kept for
   SetupThread. The old program's other threads and DMAC handlers removed too: their code is gone (unverified)"
  (declare (type (unsigned-byte 32) entry gp argc argv))
  (let ((c (max 1 *cur*)) (i 0) (n 0))
    (declare (type (unsigned-byte 32) c i n))
    ;; the strings first: the new program's own start may write over them
    (loop while (< n (min argc 64)) do
      (let ((a (peek32 (+ argv (* 4 n)))) (j 0))
        (declare (type (unsigned-byte 32) a j))
        (when (>= (+ i 1) +exec-args-max+)
          (say 0 "kern: ExecPS2's arguments past " (udec +exec-args-max+) " bytes are not kept: " (udec (- argc n))
               " of " (udec argc) " lost")
          (return))
        (loop (let ((b (if (>= (+ i 1) +exec-args-max+) 0 (ram-read8 (ee-addr (+ a j))))))
                (mem-write 8 (+ *exec-args* i) b)
                (setq i (+ i 1) j (+ j 1))
                (when (= b 0) (return))))
        (setq n (+ n 1))))
    (setq *exec-argc* n *exec-args-len* i)
    (loop for id from 1 below +max-thr+ do
      (unless (= id c) (setf (aref *thr-status* id) 0 (aref *thr-wait* id) 0)))
    (dotimes (h +max-handlers+) (setf (aref *h-kind* h) 0))
    ;; no custom syscall's function is still running (its frames dropped, EXL clear); the table stays, as the
    ;; kernel's patches do
    (setq *intc-mask* 0 *custom-depth* 0)
    (setf (aref (mips-cop0 *ee*) 12) (logand (aref (mips-cop0 *ee*) 12) (lognot 2)))
    (setf (aref *thr-status* c) 1 (aref *thr-wait* c) 0 (aref *thr-prio* c) 0 (aref *thr-init-prio* c) 0
          (aref *thr-entry* c) entry (aref *thr-gp* c) gp)
    (setq *cur* c)
    (setf (aref (mips-gpr *ee*) 28) gp (aref (mips-gpr *ee*) 29) (- +ram-size+ #x100))
    (isa.mips:mips-reset *ee* entry))
  nil)

;;; ---- semaphores (sc_CreateSema ... sc_ReferSemaStatus) -------------------------------------

(defun sc-signal-sema (id)
  (declare (type (unsigned-byte 32) id))
  (if (not (sema-ok id))
      -1
      (let ((w (sema-waiter id)))
        (if (/= w 0)
            (thr-wake w id)
            (setf (aref *sema-count* id) (+ (aref *sema-count* id) 1)))
        id)))

;;; ---- declarative EE syscall hooks (:mips-eabi64, src/core/hook.lisp) ------------------------

(define-swi-hook-macro defps2-sc
  :abi :mips-eabi64
  :at #x80000180
  :selector :imm
  :selector-mask nil
  :prefix "PS2/SC-"
  :package :sys.ps2
  :outcomes (:go :blocked :ended)
  :cpu-sym nil
  :extra-params ((n (signed-byte 32)))
  :arg-type (unsigned-byte 32)
  :reg-form (lambda (idx) `(gpr32 ,(abi-reg-number 'mips-eabi64 (nth idx (abi-args 'mips-eabi64 :int)))))
  :stack-form (lambda (off) `(peek32 (+ (gpr32 ,(abi-number mips-eabi64 :sp)) ,off)))
  :ret-form (lambda (place expr) (declare (ignore place)) `(set-v0 ,expr)))

;; Zero-returning stubs and unimplemented syscall families
(defps2-sc (1 5 8 9 #x0B #x0D #x0E #x0F #x27 #x28 #x4A #x4C #x4D #x4E #x4F
            #x60 #x61 #x62 #x64 #x66 #x68 #x6A #x6B #x6C #x6D #x6E #x72 #x75 #x7B #x7D #x7E)
  "ps2::Stub0" :ret :i32 :args () 0)

(defps2-sc (6 #x0A #x50 #x51 #x52 #x53) "ps2::TodoSyscall" :ret :i32 :args ()
  (kern-todo n)
  0)

(defps2-sc 2 "ps2::SetGsCrt" :ret :i32 :args ((interlace :u32) (mode :u32) (field :u32))
  (gs-priv-write *gsm* #x20 (logior (if (= interlace 0) 0 1) (if (= field 0) 0 2)) 64)
  (video-mode-set (logand mode #xFF))
  0)

(defps2-sc 4 "ps2::Exit" :ret :void :args () :outcomes (:go :ended)
  (setq *kern-exit* 1))

(defps2-sc 7 "ps2::ExecPS2" :ret :void :args ((entry :u32) (gp :u32) (argc :u32) (argv :addr))
  (sc-exec-ps2 entry gp argc argv))

(defps2-sc #x10 "ps2::AddIntcHandler" :ret :i32 :args ((cause :u32) (handler :addr) (next :u32) (arg :u32))
  (handler-add 1 cause handler next arg))

(defps2-sc #x12 "ps2::AddDmacHandler" :ret :i32 :args ((cause :u32) (handler :addr) (next :u32) (arg :u32))
  (handler-add 2 cause handler next arg))

(defps2-sc (#x11 #x13) "ps2::RemoveHandler" :ret :i32 :args ((cause :u32) (h :u32))
  (when (and (> h 0) (< h +max-handlers+)) (setf (aref *h-kind* h) 0))
  0)

(defps2-sc (#x14 #x1A) "ps2::EnableIntc" :ret :i32 :args ((cause :u32))
  (let* ((m (ash 1 (logand cause 15)))
         (prev (if (= (logand *intc-mask* m) 0) 1 0)))
    (setq *intc-mask* (logior *intc-mask* m))
    prev))

(defps2-sc (#x15 #x1B) "ps2::DisableIntc" :ret :i32 :args ((cause :u32))
  (let* ((m (ash 1 (logand cause 15)))
         (prev (if (= (logand *intc-mask* m) 0) 0 1)))
    (setq *intc-mask* (logand *intc-mask* (lognot m)))
    prev))

(defps2-sc (#x16 #x1C) "ps2::EnableDmac" :ret :i32 :args ((cause :u32))
  (let* ((m (ash 1 (+ 16 (logand cause 15))))
         (prev (if (= (logand (d-stat) m) 0) 1 0)))
    (setf (d-stat) (logior (d-stat) m))
    prev))

(defps2-sc (#x17 #x1D) "ps2::DisableDmac" :ret :i32 :args ((cause :u32))
  (let* ((m (ash 1 (+ 16 (logand cause 15))))
         (prev (if (= (logand (d-stat) m) 0) 0 1)))
    (setf (d-stat) (logand (d-stat) (lognot m)))
    prev))

(defps2-sc (#x18 #x1E #xFC #xFD) "ps2::SetAlarm" :ret :i32 :args ((hsyncs :u32) (handler :addr) (arg :u32))
  (let ((i 0) (found nil))
    (dotimes (k 64) (when (and (not found) (= (aref *alarm-used* k) 0)) (setq i k found t)))
    (if (not found)
        -1
        (progn
          (setf (aref *alarm-used* i) 1 (aref *alarm-due* i) (+ *ee-cycles* (* (logand hsyncs #xFFFF) *hsync-cycles*))
                (aref *alarm-addr* i) handler (aref *alarm-arg* i) arg (aref *alarm-gp* i) (gpr32 (ee-gp-reg))
                (aref *alarm-time* i) hsyncs)
          (+ i 1)))))

(defps2-sc (#x19 #x1F #xFE #xFF) "ps2::ReleaseAlarm" :ret :i32 :args ((id :u32))
  (let ((i (- id 1)))
    (if (and (< i 64) (= (aref *alarm-used* i) 1))
        (progn (setf (aref *alarm-used* i) 0) 0)
        -1)))

(defps2-sc #x20 "ps2::CreateThread" :ret :i32 :args ((p :addr)) (sc-create-thread p))

(defps2-sc #x21 "ps2::DeleteThread" :ret :i32 :args ((id :u32))
  (if (and (thr-valid id) (/= id *cur*) (= (aref *thr-status* id) 16))
      (progn (setf (aref *thr-status* id) 0) id)
      -1))

(defps2-sc #x22 "ps2::StartThread" :ret :i32 :args ((id :u32) (arg :u32))
  (if (and (thr-valid id) (= (aref *thr-status* id) 16))
      (progn (ctx-fresh id (aref *thr-entry* id) arg)
             (setf (aref *thr-prio* id) (aref *thr-init-prio* id))
             (thr-ready id)
             id)
      -1))

(defps2-sc #x23 "ps2::ExitThread" :ret :void :args () :outcomes (:go :ended)
  (let ((c *cur*))
    (unless (= c 0)
      (setf (aref *thr-status* c) 16 (aref *thr-wait* c) 0))))

(defps2-sc #x24 "ps2::ExitDeleteThread" :ret :void :args () :outcomes (:go :ended)
  (let ((c *cur*))
    (unless (= c 0)
      (setf (aref *thr-status* c) 0 (aref *thr-wait* c) 0))))

(defps2-sc (#x25 #x26) "ps2::TerminateThread" :ret :i32 :args ((id :u32))
  (if (and (thr-valid id) (/= id *cur*))
      (progn (setf (aref *thr-status* id) 16 (aref *thr-wait* id) 0) id)
      -1))

(defps2-sc (#x29 #x2A) "ps2::ChangeThreadPriority" :ret :i32 :args ((id :u32) (prio :u32))
  (let ((tid (if (= id 0) *cur* id)))
    (if (thr-valid tid)
        (let ((old (aref *thr-prio* tid)))
          (setf (aref *thr-prio* tid) (logand prio 127))
          (when (= (aref *thr-status* tid) 1) (thr-ready tid))
          old)
        -1)))

(defps2-sc (#x2B #x2C) "ps2::RotateThreadReadyQueue" :ret :i32 :args ((prio :u32))
  (let ((p (logand prio 127)) (first1 0))
    (declare (type (unsigned-byte 32) first1))
    (loop for id from 1 below +max-thr+ do
      (when (and (= (aref *thr-status* id) 1) (= (aref *thr-prio* id) p)
                 (or (= first1 0) (< (aref *thr-seq* id) (aref *thr-seq* first1))))
        (setq first1 id)))
    (unless (= first1 0) (thr-ready first1))
    p))

(defps2-sc (#x2D #x2E) "ps2::ReleaseWaitThread" :ret :i32 :args ((id :u32))
  (if (and (thr-valid id) (or (= (aref *thr-status* id) 4) (= (aref *thr-status* id) 12)))
      (progn (thr-wake id #xFFFFFFFE) id)
      -1))

(defps2-sc #x2F "ps2::GetThreadId" :ret :i32 :args () *cur*)
(defps2-sc (#x30 #x31) "ps2::ReferThreadStatus" :ret :i32 :args ((id :u32) (p :addr)) (sc-refer-thread id p))

(defps2-sc #x32 "ps2::SleepThread" :ret :void :args () :outcomes (:go :blocked)
  (let ((c *cur*))
    (if (> (aref *thr-wakeups* c) 0)
        (progn (setf (aref *thr-wakeups* c) (- (aref *thr-wakeups* c) 1)) (set-v0 c))
        (progn (set-v0 c) (thr-block 1 0)))))

(defps2-sc (#x33 #x34) "ps2::WakeupThread" :ret :i32 :args ((id :u32))
  (cond ((not (thr-valid id)) -1)
        ((and (= (aref *thr-wait* id) 1)
              (or (= (aref *thr-status* id) 4) (= (aref *thr-status* id) 12)))
         (thr-wake id id) id)
        (t (setf (aref *thr-wakeups* id) (+ (aref *thr-wakeups* id) 1)) id)))

(defps2-sc (#x35 #x36) "ps2::CancelWakeupThread" :ret :i32 :args ((id :u32))
  (let ((tid (if (= id 0) *cur* id)))
    (if (thr-valid tid)
        (let ((old (aref *thr-wakeups* tid)))
          (setf (aref *thr-wakeups* tid) 0)
          old)
        -1)))

(defps2-sc (#x37 #x38) "ps2::SuspendThread" :ret :i32 :args ((id :u32))
  (cond ((not (thr-valid id)) -1)
        ((= (aref *thr-status* id) 1) (setf (aref *thr-status* id) 8) id)
        ((= (aref *thr-status* id) 4) (setf (aref *thr-status* id) 12) id)
        (t -1)))

(defps2-sc (#x39 #x3A) "ps2::ResumeThread" :ret :i32 :args ((id :u32))
  (cond ((not (thr-valid id)) -1)
        ((= (aref *thr-status* id) 8) (thr-ready id) id)
        ((= (aref *thr-status* id) 12) (setf (aref *thr-status* id) 4) id)
        (t -1)))

(defps2-sc #x3C "ps2::SetupThread" :ret :i32 :args ((gp :u32) (stack :u32) (size :u32) (args :addr))
  (sc-setup-thread gp stack size args))

(defps2-sc #x3D "ps2::SetupHeap" :ret :i32 :args ((base :u32) (size :u32))
  (let ((c (max 1 *cur*)))
    (setf (aref *thr-heap* c) (if (= size #xFFFFFFFF) (aref *thr-stack* c) (wrap 32 (+ base size))))
    (aref *thr-heap* c)))

(defps2-sc #x3E "ps2::EndOfHeap" :ret :i32 :args () (aref *thr-heap* (max 1 *cur*)))

(defps2-sc #x40 "ps2::CreateSema" :ret :i32 :args ((p :addr))
  (let ((id 0))
    (loop for s from 1 below +max-sema+ do
      (when (= (aref *sema-used* s) 0) (setq id s) (return)))
    (if (= id 0)
        -1
        (progn (setf (aref *sema-used* id) 1
                     (aref *sema-max* id) (sext 32 (peek32 (+ p 4)))
                     (aref *sema-init* id) (sext 32 (peek32 (+ p 8)))
                     (aref *sema-count* id) (sext 32 (peek32 (+ p 8)))
                     (aref *sema-attr* id) (peek32 (+ p 16)) (aref *sema-option* id) (peek32 (+ p 20)))
               id))))

(defps2-sc (#x41 #x49) "ps2::DeleteSema" :ret :i32 :args ((id :u32))
  (if (sema-ok id)
      (progn (loop (let ((w (sema-waiter id))) (when (= w 0) (return)) (thr-wake w #xFFFFFFFF)))
             (setf (aref *sema-used* id) 0) id)
      -1))

(defps2-sc (#x42 #x43) "ps2::SignalSema" :ret :i32 :args ((id :u32)) (sc-signal-sema id))

(defps2-sc #x44 "ps2::WaitSema" :ret :void :args ((id :u32)) :outcomes (:go :blocked)
  (cond ((not (sema-ok id)) (set-v0 -1))
        ((> (aref *sema-count* id) 0)
         (setf (aref *sema-count* id) (- (aref *sema-count* id) 1))
         (set-v0 id))
        ((= *in-irq* 1) (set-v0 -1))
        (t (set-v0 id) (thr-block 2 id))))

(defps2-sc (#x45 #x46) "ps2::PollSema" :ret :i32 :args ((id :u32))
  (if (and (sema-ok id) (> (aref *sema-count* id) 0))
      (progn (setf (aref *sema-count* id) (- (aref *sema-count* id) 1)) id)
      -1))

(defps2-sc (#x47 #x48) "ps2::ReferSemaStatus" :ret :i32 :args ((id :u32) (p :addr))
  (if (sema-ok id)
      (progn (unless (= p 0)
               (poke32 p (aref *sema-count* id)) (poke32 (+ p 4) (aref *sema-max* id))
               (poke32 (+ p 8) (aref *sema-init* id)) (poke32 (+ p 12) (sema-waiters id))
               (poke32 (+ p 16) (aref *sema-attr* id)) (poke32 (+ p 20) (aref *sema-option* id)))
             id)
      -1))

(defps2-sc #x4B "ps2::GetOsdConfigParam" :ret :i32 :args ((p :addr))
  (unless (= p 0) (poke32 p (osd-config-word)))
  0)

(defps2-sc #x6F "ps2::GetOsdConfigParam2" :ret :i32 :args ((p :addr) (len :u32))
  (unless (= p 0) (dotimes (i len) (ram-write8 (ee-addr (+ p i)) 0)))
  0)

(defps2-sc (#x5C #x5E) "ps2::EnableHandler" :ret :i32 :args ((cause :u32) (h :u32))
  (when (and (> h 0) (< h +max-handlers+)) (setf (aref *h-on* h) 1))
  0)

(defps2-sc (#x5D #x5F) "ps2::DisableHandler" :ret :i32 :args ((cause :u32) (h :u32))
  (when (and (> h 0) (< h +max-handlers+)) (setf (aref *h-on* h) 0))
  0)

(defps2-sc (#x63 #x67) "ps2::GetCop0" :ret :i32 :args ((reg :u32))
  (sext 32 (aref (mips-cop0 *ee*) (logand reg 31))))

(defps2-sc #x70 "ps2::GsGetIMR" :ret :u32 :args () (wrap 32 (gsm-imr *gsm*)))

(defps2-sc #x71 "ps2::GsPutIMR" :ret :u32 :args ((imr :u32))
  (let ((old (gsm-imr *gsm*)))
    (gs-priv-write *gsm* #x1010 imr 32)
    (wrap 32 old)))

(defps2-sc #x73 "ps2::SetVSyncFlag" :ret :i32 :args ((flag :addr) (csr :addr))
  (setq *vsync-flag* flag *vsync-csr* csr)
  0)

(defps2-sc #x74 "ps2::SetSyscall" :ret :i32 :args ((k :u32) (fn :addr))
  (cond ((< k 256) (ram-write32 (+ +custom-table+ (* 4 k)) fn))
        ((= k #x12C)                ; Timer 3's INTC handler (Play!: a libcdvd's trick)
         (handler-add 1 12 fn 0 0)
         (setq *intc-mask* (logior *intc-mask* (ash 1 12)))))
  0)

(defps2-sc #x76 "ps2::SifDmaStat" :ret :i32 :args () -1)

(defps2-sc #x77 "ps2::SifSetDma" :ret :i32 :args ((p :addr) (cnt :u32))
  (let ((count (max 1 cnt)))
    (dotimes (i count)
      (let ((x (+ p (* 16 i))))
        (sif-dma (peek32 x) (peek32 (+ x 4)) (peek32 (+ x 8)) (peek32 (+ x 12))))))
  1)

(defps2-sc #x78 "ps2::SifSetDChain" :ret :i32 :args () (sif-packet-processed) 0)
(defps2-sc #x79 "ps2::SifSetReg" :ret :i32 :args ((reg :u32) (val :u32)) (sif-set-reg reg val) 0)
(defps2-sc #x7A "ps2::SifGetReg" :ret :u32 :args ((reg :u32)) (sif-get-reg reg))
(defps2-sc #x7C "ps2::Deci2Call" :ret :i32 :args ((fn :u32) (args :addr)) (deci2-call fn args))
(defps2-sc #x7F "ps2::GetMemorySize" :ret :u32 :args () +ram-size+)

(define-swi-dispatch ps2-syscall-dispatch
  :abi :mips-eabi64
  :at #x80000180
  :mask nil
  :cpu-sym nil
  :num-sym an
  :num-type (signed-byte 32)
  :extra-params ((n (signed-byte 32)))
  :otherwise ((setq *kern-unknown* (+ *kern-unknown* 1))
              (say 0 "kern: unknown syscall " (dec n) " at " (hex (wrap 32 (- (mips-pc *ee*) 4)) 8))
              (set-v0 0)))

;;; ---- the dispatcher -------------------------------------------------------------------------

(defun kern-syscall ()
  "the EE stopped on `syscall`: do it, then continue after it (or switch threads)"
  (let* ((n (sext 32 (gpr32 (ee-res-reg 1)))) (pc (mips-pc *ee*)) (an (abs n)))
    (setf (mips-exc *ee*) 0)
    (setq *kern-syscalls* (wrap 32 (+ *kern-syscalls* 1)))
    (when (and (/= *cur* 0) (= *in-irq* 0) (/= n -4096) (/= n -4097)) (setf (aref *thr-last-sc* *cur*) (wrap 32 n)))
    (say-syscall n)
    (when (= n -4096)                   ; the interrupt stub: a handler returned
      (irq-return)
      (return-from kern-syscall nil))
    (when (= n -4097)                   ; a custom syscall's function returned: ra and pc again
      (when (> *custom-depth* 0)
        (setq *custom-depth* (- *custom-depth* 1))
        (setf (aref (mips-gpr *ee*) (ee-link-reg)) (aref *custom-ra* *custom-depth*)
              (aref (mips-cop0 *ee*) 12) (aref *custom-sr* *custom-depth*))
        (isa.mips:mips-reset *ee* (aref *custom-pc* *custom-depth*)))
      (return-from kern-syscall nil))
    (when (and (< an 256) (/= (ram-read32 (+ +custom-table+ (* 4 an))) 0) (< *custom-depth* 16))
      (setf (aref *custom-ra* *custom-depth*) (aref (mips-gpr *ee*) (ee-link-reg))
            (aref *custom-pc* *custom-depth*) (wrap 32 (+ pc 4))
            (aref *custom-sr* *custom-depth*) (aref (mips-cop0 *ee*) 12))
      (setf (aref (mips-cop0 *ee*) 12) (logior (aref (mips-cop0 *ee*) 12) 2))
      (setq *custom-depth* (+ *custom-depth* 1))
      (setf (aref (mips-gpr *ee*) (ee-link-reg)) +stub-custom-ret+)
      (isa.mips:mips-reset *ee* (ram-read32 (+ +custom-table+ (* 4 an))))
      (return-from kern-syscall nil))
    (isa.mips:mips-reset *ee* (wrap 32 (+ pc 4)))
    (ps2-syscall-dispatch an n)
    ;; an i-variant (libkernel's negative numbers: iSignalSema, iWakeupThread ...) switches no thread, as Play!'s
    ;; (isInt): a thread calls one with interrupts disabled, in the middle of what another thread must not see;
    ;; the thread it readied runs at the next switch (a handler's end, a syscall that may switch)
    (unless (< n 0) (kern-reschedule)))
  nil)

(defun kern-boot-idle ()
  "the EE's kernel with no thread, the IOP as KERN-BOOT leaves it: a run of an IRX alone"
  (kern-boot 0 0)
  (setf (aref *thr-status* 1) 0)
  (setq *cur* 0)
  nil)

(defun kern-boot (entry gp)
  "the main thread (1) at ENTRY, running"
  (declare (type (unsigned-byte 32) entry gp))
  ;; the stubs: addiu v1, zero, -#x1000; syscall / addiu v1, zero, #x23; syscall
  (ram-write32 +stub-irq-ret+ #x2403F000) (ram-write32 (+ +stub-irq-ret+ 4) #x0000000C)
  (ram-write32 +stub-thread-exit+ #x24030023) (ram-write32 (+ +stub-thread-exit+ 4) #x0000000C)
  (ram-write32 +stub-custom-ret+ #x2403EFFF) (ram-write32 (+ +stub-custom-ret+ 4) #x0000000C)
  (setf (aref *thr-status* 1) 1 (aref *thr-prio* 1) 0 (aref *thr-init-prio* 1) 0 (aref *thr-entry* 1) entry
        (aref *thr-stack* 1) (- +ram-size+ #x10000) (aref *thr-stack-size* 1) #x10000 (aref *thr-seq* 1) 0)
  (setq *cur* 1)
  (r5900-reset-cop0 *ee*)
  ;; Status: CU0-2, EDI EIE, IM2 IM3, IE; kernel mode (Play!'s threads run with interrupts on)
  (setf (aref (mips-cop0 *ee*) 12) #x70030C01)
  (setf (aref (mips-gpr *ee*) 28) gp (aref (mips-gpr *ee*) 29) (- +ram-size+ #x100))
  (isa.mips:mips-reset *ee* entry)
  ;; the DMAC enabled (D_CTRL's DMAE): the console's kernel and browser use DMA before a game starts, and
  ;; games start channels without writing D_CTRL
  (setf (d-ctrl) 1)
  (dmac-cpcond0)
  (setq *iop-last-module* (stage-alloc 96) *iop-last-module-len* 0)
  (setq *exec-args* (stage-alloc +exec-args-max+) *exec-argc* 0 *exec-args-len* 0)
  ;; the IOP: its kernel, nothing of the game's on it yet
  (iop-cpu-reset)
  (iop-kernel-reset)
  (setq *iop-ee-mark* 0)
  nil)
