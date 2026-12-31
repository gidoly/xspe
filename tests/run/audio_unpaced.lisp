;;;; audio_unpaced.lisp - host-clock mode disables audio backpressure pacing (src/run/machine.lisp, src/lib/audout.lisp)
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Verifies that:
;;;;   1. Single-threaded non-host-clock mode keeps audio pacing enabled (aout-frame waits on a full card ring).
;;;;   2. Host-clock mode (MACHINE-CLOCK-HOST-P => T) sets *AOUT-UNPACED* = 1 and *AOUT-PACE* = 0 so AOUT-FRAME
;;;;      drops overflow periods without calling HOST-AUDIO-WAIT.
;;;;   3. Toggling AOUT-SET-UNPACED after AOUT-START updates *AOUT-PACE* immediately in both directions.
;;;;   4. --deterministic and --unpaced continue to disable audio pacing identically when MACHINE-CLOCK-HOST-P is NIL.

(in-package :run)

(defvar *test-host-clock* nil)

(defun machine-clock-host-p () *test-host-clock*)

(defun check (label got want)
  (if (equal got want)
      (format t "ok ~A~%" label)
      (error "FAIL ~A: got ~S, want ~S" label got want)))

(defun reset-audio-card ()
  (setq lib::*aout-state* 0 lib::*aout-committed* 0 lib::*aout-played* 0
        lib::*aout-dropped* 0 lib::*aout-skip* 0 lib::*aout-fill* 0
        lib::*aout-unpaced* 0 lib::*aout-pace* 0
        lib::*ref-aout-format* 0 lib::*ref-aout-card* t lib::*ref-aout-played* 0
        lib::*ref-aout-waits* 0 lib::*ref-aout-frames* 0 lib::*ref-aout-commits* 0
        lib::*ref-aout-hash* 2166136261 lib::*ref-aout-kept* nil lib::*ref-aout-keep* nil))

(defun push-frames (n)
  (dotimes (i n)
    (aout-frame (aud-sat16 (- (* 37 i) 32768))
                (aud-sat16 (- 32767 (* 37 i))))))

;; 1. Single-threaded non-host-clock mode: pacing stays enabled
(setq *opt-deterministic* 0 *opt-unpaced* 0 *test-host-clock* nil)
(check "non-host-clock run-audio-unpaced-p" (run-audio-unpaced-p) nil)
(reset-audio-card)
(aout-set-unpaced (if (run-audio-unpaced-p) 1 0))
(aout-start 0)
(check "non-host-clock *aout-pace*" lib::*aout-pace* 1)
(push-frames 2560)
(check "non-host-clock waits" lib::*ref-aout-waits* 6)
(check "non-host-clock dropped" (aout-dropped) 0)
(check "non-host-clock frames" lib::*ref-aout-frames* 2560)

;; 2. Host-clock mode: audio pacing disabled before aout-start, overflow dropped without host-audio-wait
(setq *opt-deterministic* 0 *opt-unpaced* 0 *test-host-clock* t)
(check "host-clock run-audio-unpaced-p" (run-audio-unpaced-p) t)
(reset-audio-card)
(aout-set-unpaced (if (run-audio-unpaced-p) 1 0))
(aout-start 0)
(check "host-clock *aout-unpaced*" lib::*aout-unpaced* 1)
(check "host-clock *aout-pace*" lib::*aout-pace* 0)
(push-frames 2560)
(check "host-clock waits" lib::*ref-aout-waits* 0)
(check "host-clock dropped" (aout-dropped) 1536)
(check "host-clock frames" lib::*ref-aout-frames* 1024)

;; 3. Post-start toggle (e.g. post-boot finalize): 1 disables pacing immediately, 0 re-enables on card
(reset-audio-card)
(aout-set-unpaced 0)
(aout-start 0)
(check "post-start initial *aout-pace*" lib::*aout-pace* 1)
(aout-set-unpaced 1)
(check "post-start unpaced *aout-pace*" lib::*aout-pace* 0)
(push-frames 2560)
(check "post-start unpaced waits" lib::*ref-aout-waits* 0)
(check "post-start unpaced dropped" (aout-dropped) 1536)
(aout-set-unpaced 0)
(check "post-start re-paced *aout-pace*" lib::*aout-pace* 1)

;; 4. --deterministic and --unpaced still disable pacing when machine-clock-host-p is NIL
(setq *test-host-clock* nil *opt-deterministic* 1 *opt-unpaced* 0)
(check "deterministic run-audio-unpaced-p" (run-audio-unpaced-p) t)
(setq *test-host-clock* nil *opt-deterministic* 0 *opt-unpaced* 1)
(check "unpaced run-audio-unpaced-p" (run-audio-unpaced-p) t)
(setq *test-host-clock* nil *opt-deterministic* 0 *opt-unpaced* 0)
(check "default run-audio-unpaced-p" (run-audio-unpaced-p) nil)

;; 5. aout-state-loaded reconciles *aout-played* and re-applies host-clock unpaced flag
(reset-audio-card)
(aout-set-unpaced 0)
(aout-start 0)
(setq lib::*aout-committed* 1024 lib::*aout-played* 0 *test-host-clock* t
      *opt-deterministic* 0 *opt-unpaced* 0)
(aout-state-loaded (if (run-audio-unpaced-p) 1 0))
(check "state-loaded synced *aout-played*" lib::*aout-played* 1024)
(check "state-loaded host-clock *aout-unpaced*" lib::*aout-unpaced* 1)
(check "state-loaded host-clock *aout-pace*" lib::*aout-pace* 0)
(setq *test-host-clock* nil)
(aout-state-loaded (if (run-audio-unpaced-p) 1 0))
(check "state-loaded non-host-clock *aout-unpaced*" lib::*aout-unpaced* 0)
(check "state-loaded non-host-clock *aout-pace*" lib::*aout-pace* 1)
