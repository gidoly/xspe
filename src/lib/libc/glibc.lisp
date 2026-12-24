;;;; glibc.lisp - the choices of xcc's library: GNU's C library's answers, the ones its programs are compared with.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; strerror's texts are the ones for Linux's numbers, the ones every sys call of the C bitcode answers in
;;;; (src/isa/cbc/sys.lisp): 0 to 40 ([LINUX-UAPI71]'s errno-base.h and errno.h) and EOVERFLOW (75).

(in-package :libc)

(libc-choose :errno '((:einval . 22) (:erange . 34) (:eoverflow . 75)))
;; glibc's categories: LC_CTYPE 0 to LC_ALL 6
(libc-choose :locale-last 6)
(libc-choose :compare :difference)
(libc-choose :tok-exhausted :end)
(libc-choose :unknown-error "Unknown error ")
(libc-choose :error-texts
  '((0 . "Success") (1 . "Operation not permitted") (2 . "No such file or directory") (3 . "No such process")
    (4 . "Interrupted system call") (5 . "Input/output error") (6 . "No such device or address")
    (7 . "Argument list too long") (8 . "Exec format error") (9 . "Bad file descriptor") (10 . "No child processes")
    (11 . "Resource temporarily unavailable") (12 . "Cannot allocate memory") (13 . "Permission denied")
    (14 . "Bad address") (15 . "Block device required") (16 . "Device or resource busy") (17 . "File exists")
    (18 . "Invalid cross-device link") (19 . "No such device") (20 . "Not a directory") (21 . "Is a directory")
    (22 . "Invalid argument") (23 . "Too many open files in system") (24 . "Too many open files")
    (25 . "Inappropriate ioctl for device") (26 . "Text file busy") (27 . "File too large")
    (28 . "No space left on device") (29 . "Illegal seek") (30 . "Read-only file system") (31 . "Too many links")
    (32 . "Broken pipe") (33 . "Numerical argument out of domain") (34 . "Numerical result out of range")
    (35 . "Resource deadlock avoided") (36 . "File name too long") (37 . "No locks available")
    (38 . "Function not implemented") (39 . "Directory not empty") (40 . "Too many levels of symbolic links")
    (75 . "Value too large for defined data type")))
;; <errno.h>'s values of <math.h>'s errors, Linux's
(libc-choose :edom 33)
(libc-choose :erange 34)
