;;;; main.lisp - the Nintendo Virtual Boy as an executable kit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.vb.main
  (:use :cl :core :lib :isa.v810 :sys.vb :run))

(in-package :sys.vb.main)

(declaim (type u64 *opt-hash* *opt-cpi* *opt-stereo*))
(defparameter *opt-hash* 0)
(defparameter *opt-cpi* 3)
(defparameter *opt-stereo* 1)

(define-machine-options "ROM: a Nintendo Virtual Boy (.vb) ROM image"
  (:number "--frame-hash" *opt-hash* "N" "print a hash of the screen every N frames (default 0: never)")
  (:number "--stereo" *opt-stereo* "MODE" "stereo mode: 0 mono red, 1 red/cyan anaglyph, 2 side-by-side (default 1)" :range (0 2))
  (:number "--cpi" *opt-cpi* "N" "V810 cycles per instruction, 1 to 64 (default 3)" :range (1 64)))

(define-state :packages (:sys.vb))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *hash-every* *opt-hash*
        *stereo-mode* (wrap 8 *opt-stereo*)
        *cpi* (wrap 32 *opt-cpi*))
  nil)

(defun virtual-usec () (vb-clock-usec))
(defun machine-size () (vb-size))
(define-machine-counters :frames *frames* :insns *insns* :clock (virtual-usec) :loaded ((apply-options)))

(defun machine-peek (address)
  "Little-endian 32-bit peek at ADDRESS in Virtual Boy 27-bit space."
  (declare (type u32 address))
  (vb-peek32 address))

(defun machine-boot ()
  (apply-options)
  (vb-reset)
  (let ((r (rom-load *opt-image*)))
    (declare (type u32 r))
    (when (= r 0) (vb-boot))
    r))

(defun machine-open ()
  (present:present-video-mode
    (if (= *stereo-mode* 2) 768 384)
    224
    (if (= *stereo-mode* 2) 24 12)
    7)
  0)

(defun machine-run (until)
  (declare (type u64 until) (ignore until))
  (setq *frame-limit* (wrap 64 (+ *frames* 1)) *insn-limit* *opt-insns* *vb-stop* 0)
  (vb-run)
  (if (= *vb-stop* 2) +run-fault+ +run-go+))

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*)
       " pc " (hex (v810-pc *cpu*) 8))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (let ((virtual (virtual-usec)))
    (say 0 "run: instructions " (udec *insns*) ", frames " (udec *frames*)
         ", pc " (hex (v810-pc *cpu*) 8) ", unmapped " (udec *unmapped*)
         ", VIP frames " (udec *vip-frames*) ", VSU samples " (udec *vsu-samples*))
    (say-run-times virtual real-us *frames* *insns*))
  nil)

(define-machine-entry)
