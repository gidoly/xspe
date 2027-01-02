;;;; main.lisp - the PS4 as a program: load a game's eboot.bin and its modules, run it, show its frames.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; The PS4's part of the emulator binary of XSPE_MACHINE=ps4 (docs/run.md,
;;;; "The PS4"); the shared options, the run loop and the summary's frame
;;;; are the run interface's (src/run/machine.lisp). IMAGE is a game's
;;;; directory (holding eboot.bin, sce_module/, sce_sys/) or an eboot.bin.

(defpackage :sys.ps4.main
  (:use :cl :core :lib :os.orbis :sys.ps4 :run))

(in-package :sys.ps4.main)

(define-machine-options "IMAGE: a PS4 game's directory (eboot.bin, sce_module/), or its eboot.bin")

(define-state :packages (:sys.x64 :os.orbis :sys.ps4))

(defun apply-options ()
  (setq *fmt-verbose* (min *opt-log* 3))
  (build-case (:services (setq os.orbis::*orbis-language* (lang-orbis (lang-id)))) (t nil)))

;;; ---- the run interface's hooks (src/run/machine.lisp) ----------------------------------------

(defun machine-size () (+ 1280 (* 65536 720)))
(defun machine-open () (present:present-video-mode 1280 720 16 9) 0)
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
          (when (= r 0) (orbis-start))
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
  (say 0 "gpu: submits " (udec *gpu-submits*) ", packets " (udec (isa.pm4:lvp-packets isa.pm4:*lvp*))
       ", draws " (udec (isa.pm4:lvp-draws isa.pm4:*lvp*)) ", flips " (udec *dsp-flips*) ", shown " (udec *dsp-shown*)
       ", drawn " (udec (present:vgx-draws present:*vkgfx*)) ", skipped " (udec (present:vgx-skips present:*vkgfx*))
       ", dispatches " (udec (isa.pm4:lvp-dispatches isa.pm4:*lvp*)) ", run " (udec (present:vgx-dispatches present:*vkgfx*))
       ", skipped " (udec (present:vgx-dispatch-skips present:*vkgfx*))))

(define-machine-entry)
