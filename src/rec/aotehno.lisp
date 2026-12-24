;;;; aotehno.lisp - a translator for another host than x86-64 writes no unwind tables: it says so.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; AOT-EH-REFUSE-BUILD (aoteh.lisp) refuses an image that unwinds before anything of it is written, so neither is
;;;; reached; each refuses, as the x86-64 one's place (aotehx.lisp).

(in-package :rec)

(defun aot-eh-no-tables ()
  (aot-refuse-start)
  (host-write-string "unwind tables are x86-64's: this translator writes none")
  (host-newline)
  nil)

(defun aot-eh-stubs (at)
  (declare (type u32 at) (ignore at))
  (aot-eh-no-tables))

(defun aot-eh-thunk (at len)
  (declare (type u32 at len) (ignore at len))
  (aot-eh-no-tables))
