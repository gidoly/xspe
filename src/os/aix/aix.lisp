;;;; aix.lisp - AIX at its library boundary: the C library's symbols and their systems.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The symbols are the subroutines of the Technical Reference that src/os/unix has a call for, in the library that
;;;; each page names, libc.a [AIXBTR]. The pages give names of errno values and flags and no numbers, so none is
;;;; declared, and a call that needs a number to take its arguments is refused.

(in-package :os.unix)

(define-unix-conv aix-ppc32-libc :boundary :library :abi aix-ppc32 :error :errno :ref "[AIXLINK] [AIXBTR]")
(define-unix-conv aix-ppc64-libc :boundary :library :abi aix-ppc64 :error :errno :ref "[AIXLINK] [AIXBTR]")

(in-package :os.aix)

(define-unix-libraries aix
  (("libc.a")
   ("_exit") ("fork") ("read") ("write") ("open") ("openat") ("close") ("lseek") ("getpid") ("getppid") ("getuid")
   ("geteuid") ("getgid") ("getegid") ("fsync") ("unlink") ("unlinkat") ("mkdir") ("mkdirat") ("rmdir") ("chdir")
   ("mmap") ("munmap") ("mprotect") ("kill") ("fstat")))

(defmacro define-aix-system (name conv)
  `(define-unix-system ,name :numbers aix :conv ,conv
     :refused (("open" "needs the oflag values, which [AIXBTR] does not give")
               ("openat" "needs the oflag values and AT_FDCWD, which [AIXBTR] does not give")
               ("lseek" "needs SEEK_SET, SEEK_CUR and SEEK_END, whose values [AIXBTR] does not give")
               ("fstat" "needs struct stat's layout, which is not declared"))))

(in-package :os.aix.ppc32)
(os:define-svc-table)
(os.aix::define-aix-system aix-ppc32 aix-ppc32-libc)

(in-package :os.aix.ppc64)
(os:define-svc-table)
(os.aix::define-aix-system aix-ppc64 aix-ppc64-libc)
