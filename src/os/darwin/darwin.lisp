;;;; darwin.lisp - ISA-parametric Darwin/XNU BSD syscall, Mach trap, TLS page & libSystem HLE core.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :os.darwin)

;; Mach port names (deterministic non-zero send-right names)
(defconstant +mach-reply-port+  os.mach:+reply-port+)
(defconstant +mach-thread-self+ os.mach:+thread-self+)
(defconstant +mach-task-self+   os.mach:+task-self+)
(defconstant +mach-host-self+   os.mach:+host-self+)

;; Darwin BSD errno values
(defconstant +ebadf+  9)
(defconstant +enomem+ 12)
(defconstant +einval+ 22)
(defconstant +enosys+ 78)

;; BSD syscall numbers (XNU bsd/kern/syscalls.master)
(defconstant +sys-exit+               1)
(defconstant +sys-read+               3)
(defconstant +sys-write+              4)
(defconstant +sys-getpid+            20)
(defconstant +sys-munmap+            73)
(defconstant +sys-gettimeofday+     116)
(defconstant +sys-mmap+             197)
(defconstant +sys-bsdthread-reg+    366)
(defconstant +sys-thread-selfid+    372)

;; Mach trap magnitudes (XNU osfmk/kern/syscall_sw.c)
(defconstant +trap-mach-abstime+      3)  ; -3  MACH_ARM_TRAP_ABSTIME
(defconstant +trap-mach-conttime+     4)  ; -4  MACH_ARM_TRAP_CONTTIME
(defconstant +trap-mach-reply-port+  os.mach:+trap-reply-port+)  ; -26 _kernelrpc_mach_reply_port
(defconstant +trap-mach-thread-self+ os.mach:+trap-thread-self+)  ; -27 thread_self_trap
(defconstant +trap-mach-task-self+   os.mach:+trap-task-self+)  ; -28 task_self_trap
(defconstant +trap-mach-host-self+   os.mach:+trap-host-self+)  ; -29 host_self_trap
(defconstant +trap-mach-timebase+    89)  ; -89 mach_timebase_info_trap

;; libSystem HLE symbol stub IDs (each stub at +stub-base+ + id*8)
(defconstant +stub-unresolved+   0)
(defconstant +stub-puts+         1)
(defconstant +stub-write+        2)
(defconstant +stub-malloc+       3)
(defconstant +stub-calloc+       4)
(defconstant +stub-free+         5)
(defconstant +stub-memcpy+       6)
(defconstant +stub-memset+       7)
(defconstant +stub-exit+         8)
(defconstant +stub-mach-abstime+ 9)
(defconstant +stub-getpid+      10)
(defconstant +stub-pthread-self+ 11)
(defconstant +stub-count+       12)

;; mmap tracking table (64 active anonymous regions)
(defconstant +max-mmaps+ 64)

(declaim (type u8 *bsd-last-err*)
         (type u32 *ios-pid* *bsd-calls* *mach-calls* *libsys-calls* *unhandled-syscalls*
                   *bsdthread-registered* *mmap-count* *free-count* *console-len*)
         (type u64 *heap-ptr* *mmap-ptr* *bsdthread-start* *bsdthread-wq* *bsdthread-tsd-off*)
         (type (simple-array (unsigned-byte 64) (64)) *mmap-va* *mmap-len*)
         (type (simple-array (unsigned-byte 8) (1024)) *console-buf*))

(defparameter *bsd-last-err* 0)
(defparameter *ios-pid* 1000)
(defparameter *bsd-calls* 0)
(defparameter *mach-calls* 0)
(defparameter *libsys-calls* 0)
(defparameter *unhandled-syscalls* 0)
(defparameter *bsdthread-registered* 0)
(defparameter *bsdthread-start* 0)
(defparameter *bsdthread-wq* 0)
(defparameter *bsdthread-tsd-off* 0)
(defparameter *heap-ptr* +heap-base+)
(defparameter *mmap-ptr* +mmap-base+)
(defparameter *mmap-count* 0)
(defparameter *free-count* 0)
(defparameter *console-len* 0)
(defparameter *mmap-va*  (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *mmap-len* (make-array 64 :element-type '(unsigned-byte 64) :initial-element 0))
(defparameter *console-buf* (make-array 1024 :element-type '(unsigned-byte 8) :initial-element 0))

(defun darwin-reset ()
  (host-wmem-reserve +aspace-bits+)
  (setq *bsd-last-err* 0
        *ios-pid* 1000
        *bsd-calls* 0
        *mach-calls* 0
        *libsys-calls* 0
        *unhandled-syscalls* 0
        *bsdthread-registered* 0
        *bsdthread-start* 0
        *bsdthread-wq* 0
        *bsdthread-tsd-off* 0
        *heap-ptr* +heap-base+
        *mmap-ptr* +mmap-base+
        *mmap-count* 0
        *free-count* 0
        *console-len* 0)
  (dotimes (i +max-mmaps+)
    (setf (aref *mmap-va* i) 0
          (aref *mmap-len* i) 0))
  (dotimes (i 1024)
    (setf (aref *console-buf* i) 0))
  nil)

(defun ios-stub-addr (id)
  "Return the guest virtual address of libSystem HLE trampoline ID."
  (declare (type u32 id))
  (wrap 64 (+ +stub-base+ (* id 8))))

(declaim (notinline ios-install-stubs))
(defun ios-install-stubs ()
  "Populate libSystem HLE trampolines at +stub-base+ and exit thunk at +exit-thunk+ (overridden by board abi.lisp)."
  nil)

(defun darwin-tls-page-init ()
  "Initialise standard Darwin libpthread TSD slot layout in wide memory at +tls-base+."
  ;; Clear first 512 bytes of TSD page
  (dotimes (i 64)
    (ios-w64 (wrap 64 (+ +tls-base+ (* i 8))) 0))
  ;; Standard Darwin libpthread TSD slot layout (libpthread tsd_private.h)
  (ios-w64 (wrap 64 (+ +tls-base+ #x00)) +tls-base+)         ; slot 0: pthread_self()
  (ios-w64 (wrap 64 (+ +tls-base+ #x08)) (+ +tls-base+ #x800)) ; slot 1: errno pointer
  (ios-w64 (wrap 64 (+ +tls-base+ #x10)) +mach-reply-port+)  ; slot 2: mig_reply_port
  (ios-w64 (wrap 64 (+ +tls-base+ #x18)) +mach-thread-self+) ; slot 3: mach_thread_self
  (ios-w64 (wrap 64 (+ +tls-base+ #x20)) +stack-top+)        ; slot 4: stack top
  (ios-w64 (wrap 64 (+ +tls-base+ #x28)) #x5A5A5A5A5A5A5A5A) ; slot 5: stack guard
  (ios-w64 (wrap 64 (+ +tls-base+ #x800)) 0)                 ; errno storage = 0
  nil)

;;; ---- Console output buffer -----------------------------------------------------------------

(defun console-push-byte (b)
  (declare (type u8 b))
  (when (< *console-len* 1024)
    (setf (aref *console-buf* *console-len*) b)
    (mem-write 8 (+ +console-mem+ *console-len*) b)
    (setq *console-len* (+ *console-len* 1)))
  nil)

(defun ios-flush-console ()
  "Print captured console bytes (trimmed of trailing newline) if non-empty."
  (when (> *console-len* 0)
    (let ((n *console-len*))
      (declare (type u32 n))
      (loop while (and (> n 0)
                       (let ((c (aref *console-buf* (- n 1))))
                         (declare (type u8 c))
                         (or (= c 10) (= c 13))))
            do (setq n (- n 1)))
      (when (> n 0)
        (say 0 "ios console: " (text +console-mem+ n)))))
  nil)

(defun darwin-write-guest (fd buf count)
  "Write COUNT bytes from guest VA BUF to console if FD is 1 or 2 -> bytes written, or -1."
  (declare (type u32 fd) (type u64 buf count))
  (if (or (= fd 1) (= fd 2))
      (let ((n (min count 1024))
            (i 0))
        (declare (type u64 n i))
        (loop while (< i n) do
          (console-push-byte (ios-r8 (wrap 64 (+ buf i))))
          (setq i (+ i 1)))
        (wrap 64 count))
      #xFFFFFFFFFFFFFFFF))

;;; ---- Heap & anonymous mmap allocators ------------------------------------------------------

(defun ios-heap-alloc (sz zero-p)
  (declare (type u64 sz) (type u8 zero-p))
  (let* ((req (if (> sz 0) sz 16))
         (aligned (logand (wrap 64 (+ req 15)) #xFFFFFFFFFFFFFFF0))
         (p *heap-ptr*))
    (declare (type u64 req aligned p))
    (if (> (+ p aligned) +heap-limit+)
        0
        (progn
          (setq *heap-ptr* (+ p aligned))
          (when (= zero-p 1)
            (let ((i 0))
              (declare (type u64 i))
              (loop while (< i aligned) do
                (ios-w8 (wrap 64 (+ p i)) 0)
                (setq i (+ i 1)))))
          p))))

(defun ios-mmap-alloc (hint len flags)
  (declare (type u64 hint len) (type u32 flags) (ignore flags))
  (when (= len 0) (return-from ios-mmap-alloc 0))
  (let* ((aligned (logand (wrap 64 (+ len (- +page-size+ 1))) #xFFFFFFFFFFFFC000))
         (va (if (and (>= hint +mmap-base+) (< (+ hint aligned) +mmap-limit+)
                      (= (logand hint (- +page-size+ 1)) 0))
                 hint
                 *mmap-ptr*)))
    (declare (type u64 aligned va))
    (when (> (+ va aligned) +mmap-limit+)
      (return-from ios-mmap-alloc 0))
    (when (= va *mmap-ptr*)
      (setq *mmap-ptr* (+ va aligned)))
    ;; Zero newly mapped pages (bounded to first 1 MiB for fast deterministic startup)
    (let ((zlen (min aligned #x100000))
          (i 0))
      (declare (type u64 zlen i))
      (loop while (< i zlen) do
        (ios-w64 (wrap 64 (+ va i)) 0)
        (setq i (+ i 8))))
    ;; Record in mapping table
    (dotimes (slot +max-mmaps+)
      (when (= (aref *mmap-len* slot) 0)
        (setf (aref *mmap-va* slot) va
              (aref *mmap-len* slot) aligned)
        (setq *mmap-count* (+ *mmap-count* 1))
        (return)))
    va))

(defun ios-munmap (va len)
  (declare (type u64 va len) (ignore len))
  (dotimes (slot +max-mmaps+)
    (when (and (> (aref *mmap-len* slot) 0) (= (aref *mmap-va* slot) va))
      (setf (aref *mmap-va* slot) 0
            (aref *mmap-len* slot) 0)
      (when (> *mmap-count* 0)
        (setq *mmap-count* (- *mmap-count* 1)))
      (return-from ios-munmap 0)))
  0)

;;; ---- ISA-parametric BSD syscall, Mach trap & libSystem HLE dispatch ------------------------

(defun darwin-bsd-call (num a0 a1 a2 a3 a4 a5)
  "Execute Darwin/XNU BSD syscall NUM with up to 6 u64 arguments.
   Sets *BSD-LAST-ERR* to 0 on success (returns value) or 1 on error (returns positive errno)."
  (declare (type u32 num) (type u64 a0 a1 a2 a3 a4 a5) (ignorable a2 a4))
  (setq *bsd-calls* (+ *bsd-calls* 1)
        *bsd-last-err* 0)
  (cond
    ((= num +sys-exit+)
     (setq *exit-code* (logand a0 #xFF)
           *ios-stop* 2)
     0)
    ((= num +sys-read+)
     (if (= (logand a0 #xFFFFFFFF) 0)
         0
         (progn (setq *bsd-last-err* 1) +ebadf+)))
    ((= num +sys-write+)
     (let ((fd32 (logand a0 #xFFFFFFFF)))
       (declare (type u32 fd32))
       (if (or (= fd32 1) (= fd32 2))
           (darwin-write-guest fd32 a1 a2)
           (progn (setq *bsd-last-err* 1) +ebadf+))))
    ((= num +sys-getpid+)
     *ios-pid*)
    ((= num +sys-munmap+)
     (ios-munmap a0 a1)
     0)
    ((= num +sys-gettimeofday+)
     (let* ((us (darwin-clock-usec))
            (sec (+ 1700000000 (floor us 1000000)))
            (usec (mod us 1000000)))
       (declare (type u64 us sec usec))
       (when (/= a0 0)
         (ios-w64 a0 sec)
         (ios-w32 (wrap 64 (+ a0 8)) (logand usec #xFFFFFFFF))
         (ios-w32 (wrap 64 (+ a0 12)) 0))
       (when (/= a1 0)
         (ios-w64 a1 0))
       0))
    ((= num +sys-mmap+)
     (let ((va (ios-mmap-alloc a0 a1 (logand a3 #xFFFFFFFF))))
       (declare (type u64 va))
       (if (= va 0)
           (progn (setq *bsd-last-err* 1) +enomem+)
           va)))
    ((= num +sys-bsdthread-reg+)
     (setq *bsdthread-start* a0
           *bsdthread-wq* a1
           *bsdthread-tsd-off* a5
           *bsdthread-registered* 1)
     0)
    ((= num +sys-thread-selfid+)
     1)
    (t
     (setq *unhandled-syscalls* (+ *unhandled-syscalls* 1)
           *bsd-last-err* 1)
     (say 1 "ios: unhandled BSD syscall " (udec num))
     +enosys+)))

(defun darwin-mach-call (trap a0)
  "Execute Darwin/XNU Mach trap magnitude TRAP with u64 argument A0 -> u64 result."
  (declare (type u32 trap) (type u64 a0))
  (setq *mach-calls* (+ *mach-calls* 1))
  (cond
    ((or (= trap +trap-mach-abstime+) (= trap +trap-mach-conttime+))
     (darwin-abstime))
    ((= trap +trap-mach-reply-port+) +mach-reply-port+)
    ((= trap +trap-mach-thread-self+) +mach-thread-self+)
    ((= trap +trap-mach-task-self+) +mach-task-self+)
    ((= trap +trap-mach-host-self+) +mach-host-self+)
    ((= trap +trap-mach-timebase+)
     (when (/= a0 0)
       (ios-w32 a0 (darwin-timebase-numer))
       (ios-w32 (wrap 64 (+ a0 4)) (darwin-timebase-denom)))
     0)
    (t
     (setq *unhandled-syscalls* (+ *unhandled-syscalls* 1))
     (say 1 "ios: unhandled Mach trap -" (udec trap))
     #xFFFFFFFFFFFFFFFD)))

(defun darwin-libsystem-call (id a0 a1 a2)
  "Execute bound libSystem HLE stub ID with u64 arguments A0..A2 -> u64 return value."
  (declare (type u32 id) (type u64 a0 a1 a2))
  (setq *libsys-calls* (+ *libsys-calls* 1))
  (cond
    ((= id +stub-puts+)
     (let ((p a0) (n 0))
       (declare (type u64 p) (type u32 n))
       (loop
         (let ((b (ios-r8 p)))
           (declare (type u8 b))
           (when (or (= b 0) (>= n 512)) (return))
           (console-push-byte b)
           (setq p (wrap 64 (+ p 1)) n (+ n 1))))
       (console-push-byte 10)
       (+ n 1)))
    ((= id +stub-write+)
     (darwin-write-guest (logand a0 #xFFFFFFFF) a1 a2))
    ((= id +stub-malloc+)
     (ios-heap-alloc a0 0))
    ((= id +stub-calloc+)
     (ios-heap-alloc (wrap 64 (* a0 a1)) 1))
    ((= id +stub-free+)
     (when (and (>= a0 +heap-base+) (< a0 +heap-limit+))
       (setq *free-count* (+ *free-count* 1)))
     0)
    ((= id +stub-memcpy+)
     (let ((i 0))
       (declare (type u64 i))
       (loop while (< i a2) do
         (ios-w8 (wrap 64 (+ a0 i)) (ios-r8 (wrap 64 (+ a1 i))))
         (setq i (+ i 1))))
     a0)
    ((= id +stub-memset+)
     (let ((b (logand a1 #xFF))
           (i 0))
       (declare (type u8 b) (type u64 i))
       (loop while (< i a2) do
         (ios-w8 (wrap 64 (+ a0 i)) b)
         (setq i (+ i 1))))
     a0)
    ((= id +stub-exit+)
     (setq *exit-code* (logand a0 #xFF)
           *ios-stop* 2)
     0)
    ((= id +stub-mach-abstime+)
     (darwin-abstime))
    ((= id +stub-getpid+)
     *ios-pid*)
    ((= id +stub-pthread-self+)
     +tls-base+)
    (t
     (say 0 "ios: call to unresolved libSystem symbol (stub " (udec id) ")")
     (setq *ios-stop* 3)
     0)))

;;; ---- Symbol name lookup in 32-bit staging memory (for Mach-O bind / symtab) ----------------

(defmacro stage-streq (addr literal)
  "Compile-time-unrolled ASCII NUL-terminated string comparison at staging ADDR."
  (let ((a (gensym "A"))
        (n (length literal)))
    `(let ((,a ,addr))
       (declare (type u32 ,a))
       (and ,@(loop for idx from 0 below n
                    collect `(= (mem-read 8 (+ ,a ,idx)) ,(char-code (char literal idx))))
            (= (mem-read 8 (+ ,a ,n)) 0)))))

(defun lookup-libsystem-sym (stage-str-addr)
  "Match a Mach-O symbol name at staging STAGE-STR-ADDR to a libSystem HLE stub ID (0 = unknown)."
  (declare (type u32 stage-str-addr))
  (cond
    ((or (stage-streq stage-str-addr "_puts") (stage-streq stage-str-addr "puts")) +stub-puts+)
    ((or (stage-streq stage-str-addr "_write") (stage-streq stage-str-addr "write")) +stub-write+)
    ((or (stage-streq stage-str-addr "_malloc") (stage-streq stage-str-addr "malloc")) +stub-malloc+)
    ((or (stage-streq stage-str-addr "_calloc") (stage-streq stage-str-addr "calloc")) +stub-calloc+)
    ((or (stage-streq stage-str-addr "_free") (stage-streq stage-str-addr "free")) +stub-free+)
    ((or (stage-streq stage-str-addr "_memcpy") (stage-streq stage-str-addr "memcpy")) +stub-memcpy+)
    ((or (stage-streq stage-str-addr "_memset") (stage-streq stage-str-addr "memset")) +stub-memset+)
    ((or (stage-streq stage-str-addr "_exit") (stage-streq stage-str-addr "__exit")
         (stage-streq stage-str-addr "exit")) +stub-exit+)
    ((or (stage-streq stage-str-addr "_mach_absolute_time")
         (stage-streq stage-str-addr "mach_absolute_time")) +stub-mach-abstime+)
    ((or (stage-streq stage-str-addr "_getpid") (stage-streq stage-str-addr "getpid")) +stub-getpid+)
    ((or (stage-streq stage-str-addr "_pthread_self")
         (stage-streq stage-str-addr "pthread_self")) +stub-pthread-self+)
    (t +stub-unresolved+)))
