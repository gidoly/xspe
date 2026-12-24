;;;; pixel.lisp - the TMS9918A's picture (src/isa/tms9918a, src/dev/video/tms9918) against another text of the same rules, before.lisp.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; On the random states of picture.lisp, *TMS-PICTURES* of them (few.lisp or all.lisp), both draw each line from the same
;;;; registers and memory; every pixel is compared, and after each line the status register, which tells of a fifth sprite
;;;; and of two that meet.

(in-package :dev.video.tms9918)

(declaim (type u32 *status-differs* *meet* *fifth*))
(defparameter *status-differs* 0) (defparameter *meet* 0) (defparameter *fifth* 0)

(defun picture-line (y)
  "the line, by both"
  (declare (type u32 y))
  (setq tms-before::*tms-status* *tms-status*)
  (tms-line y) (tms-before::tms-render-line y)
  (unless (= *tms-status* tms-before::*tms-status*) (setq *status-differs* (+ *status-differs* 1)))
  (when (logbitp 5 *tms-status*) (setq *meet* (+ *meet* 1)))
  (when (logbitp 6 *tms-status*) (setq *fifth* (+ *fifth* 1)))
  nil)

(define-entry main "main" ()
  (setq tms-before::*tms-vram* *tms-vram* tms-before::*tms-regs* *tms-regs*)
  (let ((bad 0))
    (declare (type u32 bad))
    (setq *status-differs* 0 *meet* 0 *fifth* 0)
    (dotimes (k *tms-pictures*)
      (tms-picture-make k)
      (dotimes (y 192) (dotimes (x 256) (unless (= (tms-pixel x y) (tms-before::tms-pixel x y)) (setq bad (+ bad 1))))))
    (host-write-string "tms9918a: ") (host-write-udec *tms-pictures*) (host-write-string " pictures, pixels that differ: ") (host-write-udec bad) (host-newline)
    (host-write-string "lines with another status: ") (host-write-udec *status-differs*) (host-write-string "; with two sprites that meet: ")
    (host-write-udec *meet*) (host-write-string ", with a fifth one: ") (host-write-udec *fifth*) (host-newline)
    (if (= (+ bad *status-differs*) 0) 0 1)))
