;;;; rsfront.lisp - a .rs file of the link: checked, then lowered beside the C units
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The Rust front end (rust/, package xcc.rust) checks and borrow checks the one crate, and rust/toir.lisp
;;;; lowers what its main reaches, through the shared IR, into the image of the C units: the start, main's
;;;; caller and the extern functions are C's. No file that the borrow checker did not pass is lowered.

(in-package :xcc)

(defun rs-unit (pn start len)
  "check the Rust file PN, whose LEN bytes are at START of the texts -> 1, or 0 after saying why"
  (declare (type (unsigned-byte 32) pn start len))
  (when (/= *rs-file* 0)
    (say "xcc: " (:st pn) ": only one .rs file, a crate, is taken in a link")
    (return-from rs-unit 0))
  (when (/= *cx-file* 0)
    (say "xcc: " (:st pn) ": a link takes a Rust file or a C++ file, not both")
    (return-from rs-unit 0))
  (setq *rs-file* pn)
  (when (>= len (- xcc.rust::+src-cap+ 8))
    (say "xcc: " (:st pn) ": too long a Rust source")
    (return-from rs-unit 0))
  (dotimes (k len) (setf (aref xcc.rust::*src* k) (tx text (+ start k))))
  (setf (aref xcc.rust::*src* len) 0)
  (setq xcc.rust::*nsrc* len)
  (let ((status (xcc.rust::rs-check)))
    (declare (type (unsigned-byte 32) status))
    (when (/= status xcc.rust::+ck-ok+)
      (if (= status xcc.rust::+ck-syntax+)
          (xcc.rust::rs-report (xcc.rust::rs-parse))
          (xcc.rust::rs-check-report status))
      (return-from rs-unit 0)))
  1)

(defun rs-nfn ()
  "a bound of the Rust functions that may be lowered"
  (if (= *rs-file* 0) 0 xcc.rust::*nitems*))

(defun rs-name (sym)
  "the name SYM of the Rust file as a name of the C units"
  (declare (type (unsigned-byte 32) sym))
  (let ((s (tx nscr)) (at (aref xcc.rust::*sym-at* sym)) (n (aref xcc.rust::*sym-len* sym)) (id 0))
    (declare (type (unsigned-byte 32) s at n id))
    (dotimes (i n) (scr-byte (aref xcc.rust::*src* (+ at i))))
    (setq id (sym-intern-scr s n))
    (setf (tx nscr) s)
    id))

(defun rs-c-label (sym)
  "the label of the C function of the Rust name SYM, 0 when no file defines it"
  (declare (type (unsigned-byte 32) sym))
  (fe-c-label (rs-name sym)))

(defun rs-mark-externs ()
  "mark the C functions that the Rust file's extern blocks name as used, so the built-in C library provides them"
  (when (/= *rs-file* 0)
    (dotimes (i xcc.rust::*nitems*)
      (let ((d (aref xcc.rust::*items* i)))
        (declare (type (unsigned-byte 32) d))
        (when (and (xcc.rust::rl-user-fn d) (xcc.rust::df-is d xcc.rust::+df-foreign+))
          (let ((nm (rs-name (aref xcc.rust::*df-sym* d))))
            (declare (type (unsigned-byte 32) nm))
            (setf (lk mark nm) (logior (lk mark nm) 2))))))))

(defun rs-roots ()
  "the C functions that the Rust file's extern blocks name are reached"
  (when (/= *rs-file* 0)
    (dotimes (i xcc.rust::*nitems*)
      (let ((d (aref xcc.rust::*items* i)))
        (declare (type (unsigned-byte 32) d))
        (when (and (xcc.rust::rl-user-fn d) (xcc.rust::df-is d xcc.rust::+df-foreign+))
          (let ((dk (def-find (rs-name (aref xcc.rust::*df-sym* d)))))
            (declare (type (unsigned-byte 32) dk))
            (when (/= dk 0) (reach-mark-sym (lw def-sym dk)))))))))

(defun rs-link ()
  "at a pass's start, after the C functions have their labels: main's label, which the C start calls -> 1,
   or 0 after saying why"
  (when (= *rs-file* 0) (return-from rs-link 1))
  (let ((lab (xcc.rust::rl-pass-begin)))
    (declare (type (unsigned-byte 32) lab))
    (when (= lab 0)
      (lerr-lit "not lowered: a .rs file without fn main")
      (return-from rs-link 0))
    (when (= (fe-bind-main lab) 2)
      (lerr-lit "main is defined by the .rs file and by a .c file")
      (return-from rs-link 0)))
  1)

(defun rs-lower ()
  "the Rust functions' words -> 1, or 0"
  (if (= *rs-file* 0) 1 (xcc.rust::rl-lower)))
