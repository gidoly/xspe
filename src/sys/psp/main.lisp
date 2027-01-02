;;;; main.lisp - the PSP as a program: load a homebrew program, run its threads, end with its exit.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The PSP's part of the emulator binary of XSPE_MACHINE=psp; the shared
;;;; options, the run loop and save states are the run interface's
;;;; (src/run/machine.lisp). IMAGE is a program: an EBOOT.PBP, a PRX or an ELF
;;;; (loader.lisp). Frames are vblanks, 59.94 a second of the guest's clock.

(defpackage :sys.psp.main
  (:use :cl :core :lib :isa.mips :sys.psp :run))

(in-package :sys.psp.main)

(define-machine-options "IMAGE: a PSP program: an EBOOT.PBP, a PRX or an ELF")

;; Version 1: isa.mips:mips moves rec-spill ahead of ictag, changing the byte layout of *cpu*. Version 2: the VFPU's
;; prefixes have slots of their own; a state before it keeps them in vfc and would load with none. Version 3: the
;; VFPU's singles lie by matrix, column and row. Version 4: GE state and display-list queue added (hle/ge.lisp).
(define-state :packages (:sys.psp) :variables (*state-version*))
(define-state-version 4)

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3)
        sys.psp::*psp-language* (lang-psp (lang-id))))

(defun machine-size () (+ 480 (* 65536 272)))
(defun machine-open () (present:present-video-mode 480 272 480 272) 0)
(defun machine-title-id ()
  (let ((img sys.psp::*img*) (len sys.psp::*img-len*))
    (declare (type u32 img len))
    (when (and (/= img 0) (>= len 40) (= (mem-read 32 img :le) #x50425000))
      (let ((off (mem-read 32 (+ img 8) :le)) (end (mem-read 32 (+ img 12) :le)))
        (declare (type u32 off end))
        (and (<= off end) (<= end len) (title-sfo-id (+ img off) (- end off) 1))))))
(defun machine-loaded () (apply-options) (rec-reset-if-any) nil)
(defun machine-frames () (floor (+ (floor *cpu-insns* 222) 0) 16683))
(defun machine-insns () *cpu-insns*)
(defun machine-clock () (floor *cpu-insns* 222))
(defun machine-peek (address) (declare (type u32 address)) (mem-read 32 (logand address #x1FFFFFFF) :le))

(defun machine-boot ()
  (apply-options)
  (stage-reset)
  (let* ((p (stage-alloc 4096)) (n (host-arg *opt-image* p 4096)))
    (if (<= n 0)
        fmt-e-io
        (let ((r (psp-load p (wrap 32 n))))
          (when (= r fmt-ok) (ge-hle-reset) (hle-start p (wrap 32 n)))
          r))))

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (let ((r (cpu-run 1000000)))
    (when (= r +cpu-go+) (hle-tick))
    (cond ((= r +cpu-go+) +run-go+)
          ((= *cpu-faulted* 1) +run-fault+)
          (t +run-exit+))))

(defun machine-status ()
  (say 0 "ok insns " (udec *cpu-insns*) " pc " (hex (mips-pc *cpu*) 8)))

;; the recompiler's counts (src/rec/psp.lisp, REC-SUMMARY), in a build that has it
(defmacro psp-rec-summary ()
  (let ((f (and (find-package :rec) (find-symbol "REC-SUMMARY" :rec))))
    (and f (fboundp f) `(,f))))

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (hle-say-summary)
  (say 0 "run: instructions " (udec *cpu-insns*) ", imports " (udec *imp-count*) " (" (udec *imp-known*)
       " with an HLE), virtual " (udec (floor *cpu-insns* 222000)) " ms, real " (udec (floor real-us 1000)) " ms")
  (rec-say-summary)
  (psp-rec-summary))

(define-machine-entry)
