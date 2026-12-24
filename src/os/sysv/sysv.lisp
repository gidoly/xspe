;;;; sysv.lisp - System V Release 4 at its library boundary: the C library's symbols and their systems.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A conforming program gets the system's services from a shared library, by name; the ABI does not define the trap
;;;; of a service ([SYSVGABI] 6, "C Library"). The symbols are those of figures 6-2 and 6-3 there that src/os/unix
;;;; has a call for. Each symbol of figure 6-3 also has the synonym "_name"; _exit has none.

(in-package :os.unix)

(define-unix-conv sysv-i386-libc :boundary :library :abi sysv-i386 :error :errno :ref "[SYSVI386] 3 and 6")
(define-unix-conv sysv-mips-libsys :boundary :library :abi mips-o32 :error :errno :ref "[SYSVMIPS] 3 and 6")

(in-package :os.sysv)

;; _fxstat is fstat with a version before its arguments ([SYSVI386] 6 and [SYSVMIPS] 6, "Additional Entry Points")
(defmacro define-sysv-libraries (numbering &rest names)
  `(define-unix-libraries ,numbering
     (,names
      ("_exit") ("fork" "_fork") ("read" "_read") ("write" "_write") ("open" "_open") ("close" "_close")
      ("lseek" "_lseek") ("getpid" "_getpid") ("getppid" "_getppid") ("getuid" "_getuid") ("geteuid" "_geteuid")
      ("getgid" "_getgid") ("getegid" "_getegid") ("dup" "_dup") ("dup2" "_dup2") ("fsync" "_fsync")
      ("unlink" "_unlink") ("mkdir" "_mkdir") ("rmdir" "_rmdir") ("chdir" "_chdir") ("mmap" "_mmap")
      ("munmap" "_munmap") ("mprotect" "_mprotect") ("kill" "_kill") ("_fxstat"))))

;; the generic ABI's figure 6-1 and the Intel386 supplement's
(define-sysv-libraries sysv-i386 "libc.so.1" "/usr/lib/libc.so.1")
;; [SYSVMIPS] names the library libsys and gives no file name for it: an import that names a file is not bound
(define-sysv-libraries sysv-mips "libsys")

(in-package :os.sysv.i386)
(os:define-svc-table)
(define-unix-system sysv-i386 :numbers sysv-i386 :conv sysv-i386-libc
  :refused (("_fxstat" "needs struct stat's layout, which is not declared")))

(in-package :os.sysv.mips)
(os:define-svc-table)
(define-unix-system sysv-mips :numbers sysv-mips :conv sysv-mips-libsys
  :refused (("_fxstat" "needs struct stat's layout, which is not declared")))
