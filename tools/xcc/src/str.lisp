;;;; str.lisp - the strings of a run: an argument, a file's name, a CPU's name, as handles
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; main.c and cpu.c pass C strings about (const char *): here a string is a handle, an index of the start and
;;;; the length of its bytes in one pool, which only grows. Handle 0 is NULL, no string.

(in-package :xcc)

(defconstant +strs-cap+ (cap "strs" 65536))
(defconstant +str-bytes-cap+ (cap "str-bytes" (* 1024 1024)))

(defstore st *st*
  (n) (nbytes) (start +strs-cap+) (len +strs-cap+) (bytes +str-bytes-cap+ (unsigned-byte 8)))
(defaccess st *st*)

(defun st-begin ()
  "a new string starts at the pool's end -> its start; st-byte adds to it, st-end makes it a handle"
  (st nbytes))

(defun st-byte (c)
  (declare (type (unsigned-byte 32) c))
  (cond ((>= (st nbytes) +str-bytes-cap+) (xcc-full-sub +full-strs+ 2))
        (t (setf (st bytes (st nbytes)) (logand c 255) (st nbytes) (+ (st nbytes) 1)))))

(defun st-end (from)
  "the bytes added since FROM (st-begin's) as a new string -> its handle"
  (declare (type (unsigned-byte 32) from))
  (cond ((>= (+ (st n) 1) +strs-cap+) (xcc-full-sub +full-strs+ 1) 0)
        (t (when (= (st n) 0) (setf (st n) 1))
           (let ((h (st n)))
             (declare (type (unsigned-byte 32) h))
             (setf (st start h) from (st len h) (- (st nbytes) from) (st n) (+ h 1))
             h))))

(defmacro st-lit (text)
  "the literal TEXT as a new string -> its handle"
  `(let ((from (st-begin)))
     (declare (type (unsigned-byte 32) from))
     ,@(loop for c across text collect `(st-byte ,(char-code c)))
     (st-end from)))

(defun st-from-scr (off n)
  "the scratch's N bytes at OFF as a new string"
  (declare (type (unsigned-byte 32) off n))
  (let ((from (st-begin)))
    (declare (type (unsigned-byte 32) from))
    (dotimes (k n) (st-byte (tx scr (+ off k))))
    (st-end from)))

(defun st-sub (h from to)
  "bytes FROM to TO of string H as a new string"
  (declare (type (unsigned-byte 32) h from to))
  (let ((b (st-begin)))
    (declare (type (unsigned-byte 32) b))
    (loop for k from from below (min to (st len h)) do (st-byte (st bytes (+ (st start h) k))))
    (st-end b)))

(defun st-at (h k)
  "byte K of string H, 0 past its end (as after a C string)"
  (declare (type (unsigned-byte 32) h k))
  (if (and (/= h 0) (< k (st len h))) (st bytes (+ (st start h) k)) 0))

(defun st-length (h) (declare (type (unsigned-byte 32) h)) (if (= h 0) 0 (st len h)))

(defun st-eq (a b)
  "strcmp (A, B) == 0; NULL is no string"
  (declare (type (unsigned-byte 32) a b))
  (and (/= a 0) (/= b 0) (= (st len a) (st len b))
       (let ((same 1))
         (declare (type (unsigned-byte 8) same))
         (dotimes (k (st len a)) (when (/= (st-at a k) (st-at b k)) (setq same 0)))
         (= same 1))))

(defmacro st-is (h text)
  "is string H the literal TEXT"
  (let ((v (gensym "H")))
    `(let ((,v ,h))
       (declare (type (unsigned-byte 32) ,v))
       (and (/= ,v 0) (= (st len ,v) ,(length text))
            ,@(loop for c across text for k from 0 collect `(= (st-at ,v ,k) ,(char-code c)))))))

(defmacro st-starts (h text)
  "does string H start with the literal TEXT (strncmp)"
  (let ((v (gensym "H")))
    `(let ((,v ,h))
       (declare (type (unsigned-byte 32) ,v))
       (and (/= ,v 0) (>= (st len ,v) ,(length text))
            ,@(loop for c across text for k from 0 collect `(= (st-at ,v ,k) ,(char-code c)))))))

(defun msg-st (h) (declare (type (unsigned-byte 32) h)) (dotimes (k (st-length h)) (msg-byte (st-at h k))))
(defun out-st (h) (declare (type (unsigned-byte 32) h)) (dotimes (k (st-length h)) (out-byte (st-at h k))))
(defun scr-st (h) (declare (type (unsigned-byte 32) h)) (dotimes (k (st-length h)) (scr-byte (st-at h k))))
