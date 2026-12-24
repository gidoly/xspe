;;;; hurd.lisp - the Hurd on x86-64: how a trap enters GNU Mach, and each POSIX call's remote procedures.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A Hurd program has no system call for a POSIX call: its C library sends a message to a server (a file's, the
;;;; process server, the kernel's) with mach_msg. The procedures below are the ones that glibc 2.42's Hurd port
;;;; calls [GLIBCHURD]. The trap's registers are [GNUMACH]'s x86_64/locore.S (syscall64): rax holds the negated
;;;; number, then rdi rsi rdx r10 r8 r9; a seventh argument (mach_msg's notify) is on the stack.

(in-package :os.unix)

;; a trap returns its value alone, with no error flag
(define-unix-conv hurd-x86-64 :abi sysv-x86-64 :number "RAX" :args ("RDI" "RSI" "RDX" "R10" "R8" "R9")
  :result "RAX" :error :negated :insn "syscall" :clobbers ("rcx" "r11") :ref "[GNUMACH]")

(in-package :os.hurd)

;; no table of call numbers: the constants are those of the numbering HURD (gen/consts.lisp)
(define-unix-system hurd-x86-64 :numbers os.unix::hurd :conv os.unix::hurd-x86-64)

(define-hurd-call "_exit" ("proc_mark_exit" "task_terminate") "sysdeps/mach/hurd/_exit.c")
(define-hurd-call "read" ("io_read") "hurd/fd-read.c")
(define-hurd-call "write" ("io_write") "hurd/fd-write.c")
(define-hurd-call "open" ("dir_lookup") "hurd/lookup-retry.c")
(define-hurd-call "openat" ("dir_lookup") "hurd/lookup-at.c")
(define-hurd-call "close" ("mach_port_deallocate") "hurd/port-cleanup.c")
(define-hurd-call "lseek" ("io_seek") "sysdeps/mach/hurd/lseek.c")
(define-hurd-call "getpid" ("proc_getpids") "hurd/hurdpid.c")
(define-hurd-call "getppid" ("proc_getpids") "hurd/hurdpid.c")
(define-hurd-call "getuid" ("auth_getids") "hurd/hurdid.c")
(define-hurd-call "geteuid" ("auth_getids") "hurd/hurdid.c")
(define-hurd-call "getgid" ("auth_getids") "hurd/hurdid.c")
(define-hurd-call "getegid" ("auth_getids") "hurd/hurdid.c")
(define-hurd-call "pipe2" ("socket_create" "socket_connect2") "sysdeps/mach/hurd/socketpair.c")
(define-hurd-call "fsync" ("file_sync") "sysdeps/mach/hurd/fsync.c")
(define-hurd-call "ftruncate" ("file_set_size") "sysdeps/mach/hurd/ftruncate.c")
(define-hurd-call "unlink" ("dir_unlink") "sysdeps/mach/hurd/unlinkat.c")
(define-hurd-call "unlinkat" ("dir_unlink" "dir_rmdir") "sysdeps/mach/hurd/unlinkat.c")
(define-hurd-call "mkdir" ("dir_mkdir") "sysdeps/mach/hurd/mkdirat.c")
(define-hurd-call "mkdirat" ("dir_mkdir") "sysdeps/mach/hurd/mkdirat.c")
(define-hurd-call "rmdir" ("dir_rmdir") "sysdeps/mach/hurd/rmdir.c")
(define-hurd-call "chdir" ("dir_lookup") "hurd/hurdchdir.c")
(define-hurd-call "fstat" ("io_stat") "sysdeps/mach/hurd/fstat64.c")
(define-hurd-call "mmap" ("io_map" "vm_map") "sysdeps/mach/hurd/mmap.c")
(define-hurd-call "munmap" ("vm_deallocate") "sysdeps/mach/munmap.c")
(define-hurd-call "mprotect" ("vm_protect") "sysdeps/mach/mprotect.c")
(define-hurd-call "kill" ("proc_getmsgport" "msg_sig_post") "sysdeps/mach/hurd/kill.c")
(define-hurd-call "clock_gettime" ("host_get_time64") "sysdeps/mach/clock_gettime.c")
;; no procedure: fork makes a task and copies into it (not mapped here), dup and dup2 are glibc's own descriptor
;; table, and nanosleep is a mach_msg that receives nothing until its timeout

(eval-when (:compile-toplevel :load-toplevel :execute)
  ;; the generated traps and the shared ones are the same
  (dolist (p (list (list "mach_reply_port" os.mach:+trap-reply-port+)
                   (list "mach_thread_self" os.mach:+trap-thread-self+)
                   (list "mach_task_self" os.mach:+trap-task-self+)
                   (list "mach_host_self" os.mach:+trap-host-self+)))
    (unless (= (mach-trap-number (first p)) (second p))
      (error "os.hurd: ~A is trap ~D here, ~D in os.mach" (first p) (mach-trap-number (first p)) (second p)))))
