;;;; hpux.lisp - HP-UX at its library boundary: the C library's symbols and their systems.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The symbols are the calls of section 2 of the HP-UX Reference that src/os/unix has a call for [HPUXREF2].
;;;; errno(2) says that the numbers are in <errno.h>, and no page gives a flag's number, so none is declared, and a
;;;; call that needs a number to take its arguments is refused. [PARUN32] names libc's file, libc.2, and gives open
;;;; its primary symbol _open. No cited document names Itanium's file: an import that names a library is not bound.

(in-package :os.unix)

(define-unix-conv hpux-pa32-libc :boundary :library :abi hpux-pa32 :error :errno :ref "[PARUN32] [HPUXREF2]")
(define-unix-conv hpux-ia64-libc :boundary :library :abi hpux-ia64 :error :errno :ref "[IA64CONV] [HPUXREF2]")

(in-package :os.hpux)

(defmacro define-hpux-libraries (numbering libraries &rest open-synonyms)
  `(define-unix-libraries ,numbering
     (,libraries
      ("_exit") ("fork") ("read") ("write") ("open" ,@open-synonyms) ("close") ("lseek") ("getpid") ("getppid")
      ("getuid") ("geteuid") ("getgid") ("getegid") ("dup") ("dup2") ("fsync") ("unlink") ("mkdir") ("rmdir")
      ("chdir") ("mmap") ("munmap") ("mprotect") ("kill"))))

(define-hpux-libraries hpux-pa32 ("libc.2") "_open")
(define-hpux-libraries hpux-ia64 ())

(defmacro define-hpux-system (name numbering conv)
  `(define-unix-system ,name :numbers ,numbering :conv ,conv
     :refused (("open" "needs the oflag values, which [HPUXREF2] does not give")
               ("lseek" "needs SEEK_SET, SEEK_CUR and SEEK_END, whose values [HPUXREF2] does not give"))))

(in-package :os.hpux.pa32)
(os:define-svc-table)
(os.hpux::define-hpux-system hpux-pa32 hpux-pa32 hpux-pa32-libc)

(in-package :os.hpux.ia64)
(os:define-svc-table)
(os.hpux::define-hpux-system hpux-ia64 hpux-ia64 hpux-ia64-libc)
