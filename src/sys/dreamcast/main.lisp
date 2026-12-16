;;;; main.lisp - the Sega Dreamcast as an executable kit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(defpackage :sys.dreamcast.main
  (:use :cl :core :lib :isa.sh :sys.dreamcast :run))

(in-package :sys.dreamcast.main)

(declaim (type u64 *opt-hash* *opt-cpi*)
         (type u32 *opt-bios* *opt-flash* *opt-disc*))
(defparameter *opt-hash* 0)
(defparameter *opt-cpi* 1)
(defparameter *opt-bios* arg-none)
(defparameter *opt-flash* arg-none)
(defparameter *opt-disc* arg-none)

(define-machine-options "IMAGE: a Dreamcast SH-4 ELF32 or raw 1ST_READ.BIN binary"
  (:number "--frame-hash" *opt-hash* "N" "print a hash of the screen every N frames (default 0: never)")
  (:number "--cpi" *opt-cpi* "N" "SH-4 cycles per instruction, 1 to 64 (default 1)" :range (1 64))
  (:path "--bios" *opt-bios* "FILE" "optional 2 MiB Boot ROM")
  (:path "--flash" *opt-flash* "FILE" "optional 128 KiB Flash ROM")
  (:path "--disc" *opt-disc* "FILE" "optional GD-ROM disc image"))

(define-state :packages (:sys.dreamcast))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        *hash-every* *opt-hash*
        *cpi* (wrap 32 *opt-cpi*))
  nil)

(defun virtual-usec () (dreamcast-clock-usec))
(defun machine-size () (dreamcast-size))
(define-machine-counters :frames *frames* :insns *insns* :clock (virtual-usec) :loaded ((apply-options)))

(defun machine-peek (address)
  "Little-endian 32-bit peek at ADDRESS in Dreamcast physical/virtual space."
  (declare (type u32 address))
  (dc-peek32 address))

(defun machine-boot ()
  (apply-options)
  (dreamcast-reset)
  (let ((r (image-load *opt-image*)))
    (declare (type u32 r))
    (when (and (= r 0) (/= *opt-bios* arg-none)) (setq r (bios-load *opt-bios*)))
    (when (and (= r 0) (/= *opt-flash* arg-none)) (setq r (flash-load *opt-flash*)))
    (when (and (= r 0) (/= *opt-disc* arg-none)) (setq r (disc-load *opt-disc*)))
    (when (= r 0) (dreamcast-boot))
    r))

(defun machine-open ()
  (present:present-video-mode 640 480 4 3)
  0)

(defun machine-run (until)
  (declare (type u64 until) (ignore until))
  (setq *frame-limit* (wrap 64 (+ *frames* 1)) *insn-limit* *opt-insns* *dc-stop* 0)
  (dreamcast-run)
  (if (= *dc-stop* 2) +run-fault+ +run-go+))

(defun machine-status ()
  (say 0 "ok frame " (udec *frames*) " insns " (udec *insns*)
       " line " (udec *pvr-line*) " pc " (hex (sh-pc *cpu*) 8))
  nil)

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (let ((virtual (virtual-usec)))
    (say 0 "run: instructions " (udec *insns*) ", frames " (udec *frames*)
         ", pc " (hex (sh-pc *cpu*) 8) ", unmapped " (udec *unmapped*)
         ", SCIF bytes " (udec *scif-bytes*) ", TA writes " (udec *ta-writes*)
         ", tris " (udec *ta-poly-count*) ", AICA samples " (udec *aica-samples*))
    (say-run-times virtual real-us *frames* *insns*))
  nil)

(define-machine-entry)
