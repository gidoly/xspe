;;;; main.lisp - the PS5 as a program: load an executable and its modules, run it, show its frames.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The PS5's part of the emulator binary of XSPE_MACHINE=ps5; the command
;;;; line's shared options, the run loop and save states are the run
;;;; interface's (src/run/machine.lisp). IMAGE is a game's directory (its
;;;; eboot.bin, sce_module/) or an executable (a SELF or an ELF): the
;;;; shared Orbis loader (src/os/orbis/boot.lisp) loads and links it with
;;;; the PS5's parameters (params.lisp), and the shared x86-64 interpreter
;;;; (src/os/orbis/cpu.lisp) runs it, as on the PS4; its flips are shown
;;;; by the PS5's display (display.lisp). There is no GPU yet: a program that
;;;; draws with the CPU into its scan-out buffers is shown, one that submits
;;;; to libSceAgc is not.

(defpackage :sys.ps5.main
  (:use :cl :core :lib :os.orbis :sys.ps5 :run))

(in-package :sys.ps5.main)

(define-machine-options "IMAGE: a PS5 game's directory (eboot.bin, sce_module/), or its executable (SELF or ELF)")

;; the machine's state, for save states
(define-state :packages (:sys.x64 :os.orbis :sys.ps5))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3))
  (build-case (:services (setq os.orbis::*orbis-language* (lang-orbis (lang-id)))) (t nil)))

;;; ---- the run interface's hooks (src/run/machine.lisp) ----------------------------------------

(defun machine-size () (+ 1920 (* 65536 1080)))
(defun machine-open () (present:present-video-mode 1920 1080 16 9) 0)
(defun machine-title-id ()
  (cond ((/= os.orbis::*game-sfo* 0) (title-sfo-id os.orbis::*game-sfo* os.orbis::*game-sfo-size* 0))
        ((/= os.orbis::*game-param-json* 0)
         (title-json-title-id os.orbis::*game-param-json* os.orbis::*game-param-json-size*))
        (t nil)))
(define-machine-counters :frames *dsp-flips* :insns *cpu-insns* :loaded ((apply-options)))

(defun machine-boot ()
  (apply-options)
  (stage-reset)
  (let* ((p (stage-alloc 4096)) (n (host-arg *opt-image* p 4096)))
    (if (<= n 0)
        fmt-e-io
        (let ((r (orbis-load-game p (wrap 32 n))))
          (when (= r fmt-ok)
            (say 0 "ps5: entry " (hex (aref *mod-entry* 0) 8) " of " (udec *mod-count*) " modules; imports: "
                 (udec *link-lle*) " from modules, " (udec *link-hle*) " HLE, " (udec *link-unknown*) " unknown")
            (orbis-start))
          r))))

(defun machine-peek (address) (declare (type u32 address)) (mem-read 32 address :le))

;; the scheduler's timer (src/os/orbis/cpu.lisp's hooks): the display's next vblank
(defun sched-timer-next () *dsp-next-vblank*)
(defun sched-timer-due () (display-tick) nil)

(defun machine-run (until)
  (declare (type u64 until) (ignorable until))
  (let ((r (orbis-cpu-run 1000000)))
    (when (= r +cpu-go+) (hle-tick) (display-tick))
    (if (= r +cpu-go+) +run-go+ +run-exit+)))

(defun machine-summary (real-us)
  (declare (type u64 real-us))
  (when (>= *fmt-verbose* 2)
    (say 0 "cpu: at " (hex (isa.x86:x86-rip *cpu*) 8))
    (say-trail)
    (thread-say-all))
  (say 0 "run: instructions " (udec *cpu-insns*) ", hle todo calls " (udec *hle-todo-calls*)
       ", unknown calls " (udec *hle-unknown-calls*) ", real " (udec (floor real-us 1000)) " ms")
  (say 0 "display: flips " (udec *dsp-flips*) ", shown " (udec *dsp-shown*)))

(define-machine-entry)
