;;;; span.lisp - guest memory that a kernel has in one piece, by the host's own addresses.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; An access of guest memory (core/mem.lisp) asks where its bytes are, each one, and a host has to load the memory's
;;;; base again after each store, which might have changed it. A kernel that reads a long input and writes a long output
;;;; asks once for each: HOST-MEM-SPAN gives the host's address of N bytes, or 0 where they are not one piece of the host's
;;;; memory (past the top, across an aliased page). From there on they are SPAN-READ and SPAN-WRITE at that address and
;;;; what is added to it, as plain as the host has them; that they stay within the N bytes is the kernel's to see to. It
;;;; has the ordinary accesses for the 0.
;;;;
;;;; Flat and wide memory are the same to it: one text for both.

(in-package :core)

(eval-when (:compile-toplevel :load-toplevel :execute)
  (export '(host-mem-span host-wmem-span span-read span-write)))

;; the reference's addresses: a guest address with a bit that says whose it is
(defconstant +span-flat+ (ash 1 62))
(defconstant +span-wide+ (ash 1 61))

;; the host's address of the N bytes at EA of flat memory, or 0 where they are not one piece
(defhost host-mem-span ((ea (unsigned-byte 32)) (n (unsigned-byte 32))) (unsigned-byte 64)
  (if (or (= n 0) (> (+ ea n) (ash 1 32))) 0 (+ +span-flat+ ea)))
;; the same of wide memory
(defhost host-wmem-span ((ea (unsigned-byte 64)) (n (unsigned-byte 32))) (unsigned-byte 64)
  (if (or (= n 0) (> (+ ea n) +span-wide+)) 0 (+ +span-wide+ ea)))

(defmacro define-span-accesses (&rest widths)
  `(progn
     ,@(loop for w in widths
             for rd = (intern (format nil "HOST-SPAN-READ~D" w) :core)
             for wr = (intern (format nil "HOST-SPAN-WRITE~D" w) :core)
             collect `(defhost ,rd ((p (unsigned-byte 64))) (unsigned-byte ,w)
                        (if (logbitp 62 p) (mem-read ,w (wrap 32 p) :le) (wmem-read ,w (ldb (byte 61 0) p))))
             collect `(defhost ,wr ((p (unsigned-byte 64)) (v (unsigned-byte ,w))) nil
                        (if (logbitp 62 p) (mem-write ,w (wrap 32 p) v :le) (wmem-write ,w (ldb (byte 61 0) p) v))
                        nil)
             collect `(storeless-hosts ,rd))
     (storeless-hosts host-mem-span host-wmem-span)))
(define-span-accesses 8 16 32 64 128)

;; W bits at the host's address P, the byte at P the lowest
(defmacro span-read (w p) `(,(intern (format nil "HOST-SPAN-READ~D" w) :core) ,p))
(defmacro span-write (w p v) `(,(intern (format nil "HOST-SPAN-WRITE~D" w) :core) ,p ,v))
