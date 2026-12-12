;;;; main.lisp - Saturn as an executable kit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.saturn.main
  (:use :cl :core :lib :isa.sh :sys.saturn :run))

(in-package :sys.saturn.main)

(declaim (type u64 *opt-hash* *opt-load*))
(defparameter *opt-hash* 0)
(defparameter *opt-load* 0)

(define-machine-options "IMAGE: a Saturn raw SH-2 binary (.bin) or big-endian SH-2 ELF32 (.elf)"
  (:number "--frame-hash" *opt-hash* "N" "print a hash of the screen every N frames (default 0: never)")
  (:number "--load" *opt-load* "ADDR" "load/entry address in decimal for raw binaries (default 0: 06004000h)"))

(define-state :packages (:sys.saturn))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *hash-every* *opt-hash*)
  nil)

(defun virtual-usec () (saturn-clock-usec))
(defun machine-size () (saturn-size))
(define-machine-counters :frames *frames* :insns *insns* :clock (virtual-usec) :loaded ((apply-options)))

(defun machine-peek (address)
  (declare (type u32 address))
  (sat-peek32 address))

(defun machine-boot ()
  (apply-options)
  (saturn-reset)
  (when (/= *opt-load* 0) (setq *sat-load-addr* (wrap 32 *opt-load*)))
  (let ((r (saturn-load-file *opt-image*)))
    (when (= r 0) (saturn-boot))
    r))

(defun machine-open ()
  (present:present-video-mode *screen-w* *screen-h* 4 3)
  0)

(defun machine-run (until)
  (declare (type u64 until) (ignore until))
  (setq *frame-limit* (wrap 64 (+ *frames* 1)) *insn-limit* *opt-insns* *saturn-stop* 0)
  (saturn-run-frame)
  (if (= *saturn-stop* 2) +run-fault+ +run-go+))

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*)
       " line " (udec *scanline*) " pc " (hex (sh-pc *msh2*) 8)
       " ssh2 " (udec *ssh2-on*))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (let ((virtual (virtual-usec)))
    (say 0 "run: instructions " (udec *insns*) ", frames " (udec *frames*)
         ", vdp1 " (udec *vdp1-cmds-run*) ", dma " (udec *scu-dma-count*)
         ", pc " (hex (sh-pc *msh2*) 8))
    (say-run-times virtual real-us *frames* *insns*))
  nil)

(define-machine-entry)
