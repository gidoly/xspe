;;;; cxfront.lisp - a C++ file of the link: checked, then lowered beside the C units
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The C++ front end (../cxx/, package xcc.cxx) parses and checks the one C++ file, and cxx/toir.lisp
;;;; lowers what its main reaches, through the shared IR, into the image of the C units: the start, main's
;;;; caller and the functions of C linkage are C's. No file that the checker did not take is lowered.

(in-package :xcc)

(defun cx-unit (pn start len)
  "check the C++ file PN, whose LEN bytes are at START of the texts -> 1, or 0 after saying why"
  (declare (type (unsigned-byte 32) pn start len))
  (when (/= *cx-file* 0)
    (say "xcc: " (:st pn) ": only one C++ file is taken in a link")
    (return-from cx-unit 0))
  (when (/= *rs-file* 0)
    (say "xcc: " (:st pn) ": a link takes a Rust file or a C++ file, not both")
    (return-from cx-unit 0))
  (setq *cx-file* pn)
  (let ((s (tx nscr)) (ntok 0) (dstart (pp defs-start)) (dlen (pp defs-len)) (ok 0))
    (declare (type (unsigned-byte 32) s ntok dstart dlen ok))
    (scr-st pn)
    (setq ntok (xcc.cxx::cxx-preprocess (fname-from-scr s (- (tx nscr) s)) (- (tx nscr) s) start len (mn tg)))
    (setf (tx nscr) s (pp cxx) 0 (pp defs-start) dstart (pp defs-len) dlen)
    (cond ((= ntok 0)
           (dotimes (k (pp nperr)) (msg-byte (pp perr k)))
           (say ""))
          (t (let ((status (xcc.cxx::cxx-check ntok)))
               (declare (type (unsigned-byte 32) status))
               (if (= status xcc.cxx::+ck-ok+)
                   (setq ok 1)
                   (xcc.cxx::cxx-check-report status)))))
    ok))

(defun cx-nfn ()
  "a bound of the C++ functions that may be lowered, and one for the initializers"
  (if (= *cx-file* 0) 0 (+ (min xcc.cxx::*nents* xcc.cxx::+lq-cap+) 1)))

(defun cx-mark-externs ()
  "mark the C functions that the C++ file declares with C linkage as used, so the built-in C library provides them"
  (when (/= *cx-file* 0)
    (dotimes (i xcc.cxx::*nents*)
      (let ((e (+ i 1)))
        (declare (type (unsigned-byte 32) e))
        (when (and (= (xcc.cxx::ek e) xcc.cxx::+e-func+) (xcc.cxx::eflag e xcc.cxx::+ef-cname+))
          (let ((nm (xcc.cxx::esym e)))
            (declare (type (unsigned-byte 32) nm))
            (setf (lk mark nm) (logior (lk mark nm) 2))))))))

(defun cx-roots ()
  "the C functions that the C++ file declares with C linkage are reached"
  (when (/= *cx-file* 0)
    (dotimes (i xcc.cxx::*nents*)
      (let ((e (+ i 1)))
        (declare (type (unsigned-byte 32) e))
        (when (and (= (xcc.cxx::ek e) xcc.cxx::+e-func+) (xcc.cxx::eflag e xcc.cxx::+ef-cname+))
          (let ((dk (def-find (xcc.cxx::esym e))))
            (declare (type (unsigned-byte 32) dk))
            (when (/= dk 0) (reach-mark-sym (lw def-sym dk)))))))))

(defun cx-link ()
  "at a pass's start, after the C functions have their labels: main's label, which the C start calls -> 1,
   or 0 after saying why"
  (when (= *cx-file* 0) (return-from cx-link 1))
  (let ((lab (xcc.cxx::cx-pass-begin)))
    (declare (type (unsigned-byte 32) lab))
    (when (= lab 0)
      (lerr-lit "not lowered: a C++ file without main")
      (return-from cx-link 0))
    (when (= (fe-bind-main lab) 2)
      (lerr-lit "main is defined by the C++ file and by a C file")
      (return-from cx-link 0)))
  1)

(defun cx-lower ()
  "the C++ functions' words -> 1, or 0"
  (if (= *cx-file* 0) 1 (xcc.cxx::cx-lower-all)))
