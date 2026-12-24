;;;; consts.lisp - Oracle Solaris's errno constants, and the open and mapping constants of SPARC.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Written by hand. [SOLINTRO] numbers each errno name, for every processor: the values that System V's supplements
;;;; have too come from DEFINE-SYSV-ERRNO, which the list agrees with, and the others are here. No manual page gives
;;;; the value of an open or mapping flag. [SYSVSPARC] gives SPARC's; nothing that was read gives AMD64's.

(in-package :os.solaris)

(defmacro define-solaris-errno (numbering)
  `(os.sysv::define-sysv-errno ,numbering
     ("ECANCELED" 47) ("ENOTSUP" 48) ("EDQUOT" 49) ("ECKSUM" 50) ("EFRAGS" 51) ("EXFULL" 52) ("ENOKEY" 53)
     ("EOWNERDEAD" 58) ("ENOTRECOVERABLE" 59) ("ELOCKUNMAPPED" 72) ("ENOTACTIVE" 73) ("EADI" 75) ("ELIBACC" 83)
     ("ELIBBAD" 84) ("ELIBSCN" 85) ("ELIBMAX" 86) ("ELIBEXEC" 87) ("EILSEQ" 88) ("ENOTSOCK" 95)
     ("EDESTADDRREQ" 96) ("EMSGSIZE" 97) ("EPROTOTYPE" 98) ("ENOPROTOOPT" 99) ("EPROTONOSUPPORT" 120)
     ("ESOCKTNOSUPPORT" 121) ("EOPNOTSUPP" 122) ("EPFNOSUPPORT" 123) ("EAFNOSUPPORT" 124) ("EADDRINUSE" 125)
     ("EADDRNOTAVAIL" 126) ("ENETDOWN" 127) ("ENETUNREACH" 128) ("ENETRESET" 129) ("ECONNRESET" 131)
     ("ENOBUFS" 132) ("EISCONN" 133) ("ENOTCONN" 134) ("ESHUTDOWN" 143) ("ETOOMANYREFS" 144) ("ETIMEDOUT" 145)
     ("EHOSTDOWN" 147) ("EHOSTUNREACH" 148) ("EALREADY" 149) ("EINPROGRESS" 150)))

(define-solaris-errno solaris-amd64)
(define-solaris-errno solaris-sparc)

;; [SYSVSPARC] figure 6-7 (the supplement prints them in octal): no O_NDELAY
(define-unix-constants solaris-sparc :open
  ("O_RDONLY" 0) ("O_WRONLY" 1) ("O_RDWR" 2) ("O_ACCMODE" 3) ("O_APPEND" #o10) ("O_SYNC" #o20)
  ("O_NONBLOCK" #o200) ("O_CREAT" #o400) ("O_TRUNC" #o1000) ("O_EXCL" #o2000) ("O_NOCTTY" #o4000))

;; [SYSVSPARC] figure 6-17
(define-unix-constants solaris-sparc :mmap
  ("PROT_NONE" 0) ("PROT_READ" 1) ("PROT_WRITE" 2) ("PROT_EXEC" 4)
  ("MAP_SHARED" 1) ("MAP_PRIVATE" 2) ("MAP_FIXED" #x10))
