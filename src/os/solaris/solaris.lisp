;;;; solaris.lisp - Oracle Solaris at its library boundary: libc's symbols and their systems.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The symbols are those of libc.so.1's public interfaces [SOLLIBC] that src/os/unix has a call for, and ___errno.

(in-package :os.unix)

(define-unix-conv solaris-amd64-libc :boundary :library :abi sysv-x86-64 :error :errno :ref "[X86PSABI]; [SOLINTRO]")
(define-unix-conv solaris-sparc-libc :boundary :library :abi sysv-sparc :error :errno :ref "[SYSVSPARC] 3; [SOLINTRO]")

(in-package :os.solaris)

(defmacro define-solaris-libraries (numbering names &rest more)
  `(define-unix-libraries ,numbering
     (,names
      ("_exit") ("fork") ("read") ("write") ("open") ("openat") ("close") ("lseek") ("getpid") ("getppid")
      ("getuid") ("geteuid") ("getgid") ("getegid") ("dup") ("dup2") ("pipe2") ("fsync") ("ftruncate")
      ("unlink") ("unlinkat") ("mkdir") ("mkdirat") ("rmdir") ("chdir") ("mmap") ("munmap") ("mprotect")
      ("fstat") ("kill") ("nanosleep") ("clock_gettime") ("___errno") ,@more)))

(define-solaris-libraries solaris-amd64 ("libc.so.1"))
;; [SYSVSPARC] gives the C library's file name; the large file symbols are a 32-bit program's *(unverified)*
(define-solaris-libraries solaris-sparc ("libc.so.1" "/usr/lib/libc.so.1")
  ("open64") ("lseek64") ("llseek") ("mmap64") ("fstat64"))

(defmacro define-solaris-system (name &rest refused)
  "the system NAME, with what both ISAs refuse and then REFUSED"
  `(define-unix-system ,name :numbers ,name :conv ,(intern (format nil "~A-LIBC" name) :os.unix)
     :refused (("___errno" "gives errno's address: no errno object is described")
               ("fstat" "needs struct stat's layout, which is not declared")
               ,@refused)))

(in-package :os.solaris.amd64)
(os:define-svc-table)
(os.solaris::define-solaris-system solaris-amd64
  ("open" "needs the open flags' values, which no document read gives")
  ("openat" "needs the open flags' values, which no document read gives"))

(in-package :os.solaris.sparc)
(os:define-svc-table)
(os.solaris::define-solaris-system solaris-sparc
  ("openat" "needs AT_FDCWD's value, which no document read gives")
  ("open64" "large files are not described")
  ("lseek64" "takes a 64-bit offset in two words, which is not read")
  ("llseek" "takes a 64-bit offset in two words, which is not read")
  ("mmap64" "large files are not described")
  ("fstat64" "needs struct stat64's layout, which is not declared"))
