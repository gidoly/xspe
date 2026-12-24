;;;; consts.lisp - System V Release 4's errno, open and mapping constants, as each processor supplement gives them.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Written by hand from the figures of chapter 6, "Data Definitions": the Intel386 supplement's [SYSVI386] and the
;;;; MIPS supplement's [SYSVMIPS]. The two are declared apart, as each supplement gives its own. A constant that a
;;;; figure does not give is not declared.

(in-package :os.sysv)

;; the errno values that both supplements give alike: [SYSVI386] figures 6-16 to 6-18, [SYSVMIPS] figure 6-8
(defmacro define-sysv-errno (numbering &rest more)
  `(define-unix-constants ,numbering :errno
     ("EPERM" 1) ("ENOENT" 2) ("ESRCH" 3) ("EINTR" 4) ("EIO" 5) ("ENXIO" 6) ("E2BIG" 7) ("ENOEXEC" 8)
     ("EBADF" 9) ("ECHILD" 10) ("EAGAIN" 11) ("ENOMEM" 12) ("EACCES" 13) ("EFAULT" 14) ("ENOTBLK" 15)
     ("EBUSY" 16) ("EEXIST" 17) ("EXDEV" 18) ("ENODEV" 19) ("ENOTDIR" 20) ("EISDIR" 21) ("EINVAL" 22)
     ("ENFILE" 23) ("EMFILE" 24) ("ENOTTY" 25) ("ETXTBSY" 26) ("EFBIG" 27) ("ENOSPC" 28) ("ESPIPE" 29)
     ("EROFS" 30) ("EMLINK" 31) ("EPIPE" 32) ("EDOM" 33) ("ERANGE" 34) ("ENOMSG" 35) ("EIDRM" 36)
     ("ECHRNG" 37) ("EL2NSYNC" 38) ("EL3HLT" 39) ("EL3RST" 40) ("ELNRNG" 41) ("EUNATCH" 42) ("ENOCSI" 43)
     ("EL2HLT" 44) ("EDEADLK" 45) ("ENOLCK" 46) ("ENOSTR" 60) ("ENODATA" 61) ("ETIME" 62) ("ENOSR" 63)
     ("ENONET" 64) ("ENOPKG" 65) ("EREMOTE" 66) ("ENOLINK" 67) ("EADV" 68) ("ESRMNT" 69) ("ECOMM" 70)
     ("EPROTO" 71) ("EMULTIHOP" 74) ("EBADMSG" 77) ("ENAMETOOLONG" 78) ("EOVERFLOW" 79) ("ENOTUNIQ" 80)
     ("EBADFD" 81) ("EREMCHG" 82) ("ENOSYS" 89) ("ELOOP" 90) ("ERESTART" 91) ("ESTRPIPE" 92)
     ("ENOTEMPTY" 93) ("EUSERS" 94) ("ECONNABORTED" 130) ("ECONNREFUSED" 146) ("ESTALE" 151)
     ,@more))

;; 131 is printed "CONNRESET" in [SYSVI386] figure 6-18 and "ECONNRESET" in [SYSVMIPS]
(define-sysv-errno sysv-i386 ("CONNRESET" 131) ("EINPROGRESS" 150) ("ECANCELED" 158))
(define-sysv-errno sysv-mips ("ECONNRESET" 131))

;; [SYSVI386] figures 6-19 and 6-20
(define-unix-constants sysv-i386 :open
  ("O_RDONLY" 0) ("O_WRONLY" 1) ("O_RDWR" 2) ("O_ACCMODE" 3) ("O_NDELAY" #x04) ("O_APPEND" #x08) ("O_SYNC" #x10)
  ("O_NONBLOCK" #x80) ("O_CREAT" #x100) ("O_TRUNC" #x200) ("O_EXCL" #x400) ("O_NOCTTY" #x800))
;; [SYSVMIPS] figure 6-9: no O_NDELAY
(define-unix-constants sysv-mips :open
  ("O_RDONLY" 0) ("O_WRONLY" 1) ("O_RDWR" 2) ("O_ACCMODE" 3) ("O_APPEND" #x08) ("O_SYNC" #x10)
  ("O_NONBLOCK" #x80) ("O_CREAT" #x100) ("O_TRUNC" #x200) ("O_EXCL" #x400) ("O_NOCTTY" #x800))

;; [SYSVI386] figure 6-40, [SYSVMIPS] figure 6-19
(define-unix-constants sysv-i386 :mmap
  ("PROT_NONE" 0) ("PROT_READ" 1) ("PROT_WRITE" 2) ("PROT_EXEC" 4)
  ("MAP_SHARED" 1) ("MAP_PRIVATE" 2) ("MAP_FIXED" #x10))
(define-unix-constants sysv-mips :mmap
  ("PROT_NONE" 0) ("PROT_READ" 1) ("PROT_WRITE" 2) ("PROT_EXEC" 4)
  ("MAP_SHARED" 1) ("MAP_PRIVATE" 2) ("MAP_FIXED" #x10))
