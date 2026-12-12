;;;; main.lisp - FM Towns Marty as an executable kit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.towns.main
  (:use :cl :core :lib :isa.i386 :sys.towns :run))

(in-package :sys.towns.main)

(declaim (type u64 *opt-hash*))
(defparameter *opt-hash* 0)

(define-machine-options "IMAGE: a Phar Lap .EXP (MP/P3), IA-32 ELF32 (.elf) or raw flat 32-bit binary"
  (:number "--frame-hash" *opt-hash* "N" "print a hash of the 320x240 display every N frames (default 0: never)"))

(define-state :packages (:sys.towns))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *hash-every* *opt-hash*)
  nil)

(defun virtual-usec () (towns-clock-usec))
(defun machine-size () (towns-size))
(define-machine-counters :frames *frames* :insns *insns* :clock (virtual-usec) :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (towns-peek32 address))

(defun machine-boot ()
  (apply-options)
  (towns-reset)
  (let ((r (towns-load-file *opt-image*)))
    (when (= r 0) (towns-boot))
    r))

(defun machine-open ()
  (present:present-video-mode +screen-w+ +screen-h+ 320 240)
  0)

(defun machine-run (until)
  (declare (type u64 until) (ignore until))
  (setq *frame-limit* (wrap 64 (+ *frames* 1)) *insn-limit* *opt-insns* *towns-stop* 0)
  (towns-run-frame)
  (cond ((= *towns-stop* 2) +run-exit+)
        ((= *towns-stop* 3) +run-fault+)
        (t +run-go+)))

(defun machine-exit-status ()
  (wrap 32 *exit-code*))

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*)
       " eip " (hex (i386-eip *cpu*) 8) " ints " (udec *int-calls*))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (let ((virtual (virtual-usec)))
    (say 0 "run: instructions " (udec *insns*) ", frames " (udec *frames*)
         ", ints " (udec *int-calls*) ", exit " (udec *exit-code*)
         ", eip " (hex (i386-eip *cpu*) 8))
    (say-run-times virtual real-us *frames* *insns*))
  nil)

(define-machine-entry)
