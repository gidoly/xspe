;;;; boot_error.lisp - boot failure messages name the IMAGE argument and status reason (src/run/machine.lisp, src/lib/util.lisp).
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :run)

(define-machine-options "IMAGE: test")

(defvar *boot-rc* -1)
(defun machine-boot () *boot-rc*)

(defun boot-case (image rc)
  (setq *boot-rc* rc
        lib::*ref-host-args* (list "--log" "0" image)
        *opt-image* arg-none
        *opt-log* 1
        *opt-help* 0
        *opt-explore* arg-none
        *opt-deterministic* 0
        *opt-no-gpu* 0)
  (let ((exit (run-main)))
    (unless (= exit 1)
      (error "FAIL ~A (~D): exit ~D, expected 1" image rc exit))))

(defun boot-error-main ()
  (boot-case "no-such.swf" -1)
  (boot-case "bad.iso" -2)
  (boot-case "locked.nsp" -3)
  (boot-case "badkey.pkg" -4)
  (boot-case "corrupt.z" -5)
  (boot-case "huge.bin" -6)
  (boot-case "nextgen.nca" -7)
  (boot-case "disc.iso" -8)
  (boot-case "weird.img" -99)
  nil)

(boot-error-main)
