;;;; libc6.lisp - <string.h> of src/lib/libc on 6-bit characters (libc6bnd.lisp): the same declarations.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; A string is codes 1 to 63, ended by 0. Each line is a check's number and its answer.

(in-package :lib)

(defun c6-put (at n first step)
  "N characters from FIRST, each STEP on, at AT, and a 0"
  (declare (type (unsigned-byte 18) at n first step))
  (dotimes (i n) (setf (aref libc::*c6* (+ at i)) (+ 1 (mod (+ first (* i step)) 63))))
  (setf (aref libc::*c6* (+ at n)) 0))

(defun c6-sum (at n)
  (declare (type (unsigned-byte 18) at n))
  (let ((s 0))
    (declare (type (unsigned-byte 32) s))
    (dotimes (i n) (setq s (ldb (byte 32 0) (+ (* s 67) (aref libc::*c6* (+ at i))))))
    s))

(defun c6-say (v)
  (declare (type (signed-byte 60) v))
  (when (< v 0)
    (host-write-string "-")
    (setq v (- 0 v)))
  (host-write-dec v)
  (host-newline))

(define-entry main "main" ()
  ;; 16: "ABC..", 80: its copy, 144: to add, 208: work
  (c6-put 16 20 0 1)
  (c6-put 144 8 40 7)
  (c6-say (libc:lc-strlen 16))
  (libc:lc-strcpy 80 16)
  (c6-say (libc:lc-strcmp 16 80))
  (setf (aref libc::*c6* 85) 63)
  (c6-say (libc:lc-strcmp 16 80))
  (c6-say (libc:lc-strncmp 16 80 5))
  (c6-say (libc:lc-memcmp 80 16 20))
  ;; a value is converted to the 6-bit unsigned char: 70 is 6
  (c6-say (libc:lc-strchr 16 70))
  (c6-say (libc:lc-memchr 16 (+ 64 64 3) 20))
  (c6-say (libc:lc-strrchr 16 0))
  (libc:lc-strcat 80 144)
  (c6-say (libc:lc-strlen 80))
  (c6-say (c6-sum 80 30))
  (libc:lc-memset 208 (+ 128 9) 32)
  (c6-say (c6-sum 208 34))
  (libc:lc-strncpy 208 16 30)
  (c6-say (c6-sum 208 34))
  (libc:lc-memmove 211 208 20)
  (c6-say (c6-sum 208 34))
  (libc:lc-memmove 208 213 20)
  (c6-say (c6-sum 208 34))
  (c6-put 300 3 4 1)
  (c6-say (libc:lc-strstr 16 300))
  (c6-say (libc:lc-strspn 16 300))
  (c6-say (libc:lc-strcspn 16 300))
  (c6-say (libc:lc-strpbrk 16 300))
  (c6-say (libc:lc-memmem 16 20 300 3))
  (c6-say (libc:lc-strnlen 16 7))
  (c6-say (libc:lc-ffs 64))
  ;; tokens between the characters 5 to 7, with strtok and then strtok_r
  (libc:lc-strcpy 208 16)
  (let ((tok (libc:lc-strtok 208 300)))
    (declare (type (unsigned-byte 18) tok))
    (loop while (/= tok 0) do
      (c6-say tok)
      (c6-say (libc:lc-strlen tok))
      (setq tok (libc:lc-strtok 0 300))))
  (libc:lc-strcpy 208 16)
  (let ((tok (libc:lc-strtok_r 208 300 1)))
    (declare (type (unsigned-byte 18) tok))
    (loop while (/= tok 0) do
      (c6-say tok)
      (c6-say (aref libc::*c6-places* 1))
      (setq tok (libc:lc-strtok_r 0 300 1))))
  0)

#+ctil (main)
