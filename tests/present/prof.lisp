;;;; prof.lisp - tests for presenter profiling hooks (src/present/frame.lisp)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun prof-test-main ()
  ;; 1. Disabled by default: hooks are no-ops and emit zero output; first maybe-prof-present initializes *prof-inited*
  (lib:prof-reset)
  (maybe-prof-present 0)
  (format t "init-via-present: inited=~D enabled=~D~%" lib:*prof-inited* lib:*prof-enabled*)
  (lib:prof-enable 0)
  (maybe-prof-phase-void 2 (maybe-prof-finish-void 0 nil))
  (maybe-prof-finish-void 0 nil)
  (maybe-prof-upload 8192)
  (maybe-prof-dispatch)
  (maybe-prof-dispatch-skip 1)
  (maybe-prof-dispatch-skip 9)
  (maybe-prof-wait 0)
  (maybe-prof-wait 1)
  (maybe-prof-wait 17)
  (let ((pr (maybe-prof-phase 0 42)))
    (maybe-prof-present 0)
    (format t "disabled: frames=~D finishes=~D uploads=~D bytes=~D dispatches=~D skips1=~D waits=~D wait1=~D phase0=~D phase-ret=~D~%"
            lib:*prof-frames* lib:*prof-finishes* lib:*prof-uploads* lib:*prof-upload-bytes*
            lib:*prof-dispatches* (aref lib:*prof-dispatch-skipped* 1)
            lib:*prof-waits* (aref lib:*prof-wait-caller-n* 1)
            (aref lib:*prof-phase-count* 0) pr))

  ;; 2. Enable periodic report every 2 frames
  (lib:prof-enable 2)
  (maybe-prof-phase 0 10)
  (maybe-prof-phase 1 20)
  (maybe-prof-phase 2 30)
  (maybe-prof-phase 18 40)
  (maybe-prof-finish-void 0 nil)
  (maybe-prof-dispatch)
  (maybe-prof-dispatch-skip 2)
  (maybe-prof-wait 0)
  (maybe-prof-wait 1)
  (maybe-prof-present 0)
  (maybe-prof-finish-void 0 nil)
  (maybe-prof-upload 4096)
  (maybe-prof-upload 2048)
  (maybe-prof-dispatch)
  (maybe-prof-dispatch-skip 9)
  (maybe-prof-dispatch-skip 2)
  (maybe-prof-wait 2)
  (maybe-prof-wait 3)
  (maybe-prof-wait 17)
  (maybe-prof-present 0)
  (format t "after-report: total=~D win=~D finishes=~D uploads=~D dispatches=~D waits=~D phase0=~D phase2=~D~%"
          lib:*prof-frames* lib:*prof-win-frames* lib:*prof-finishes* lib:*prof-uploads*
          lib:*prof-dispatches* lib:*prof-waits*
          (aref lib:*prof-phase-count* 0) (aref lib:*prof-phase-count* 2))

  ;; 3. Disable again: no output, counters unchanged
  (lib:prof-enable 0)
  (maybe-prof-finish-void 0 nil)
  (maybe-prof-upload 1024)
  (maybe-prof-dispatch)
  (maybe-prof-dispatch-skip 1)
  (maybe-prof-wait 0)
  (maybe-prof-wait 17)
  (let ((pr (maybe-prof-phase 2 99)))
    (maybe-prof-present 0)
    (format t "after-disable: total=~D finishes=~D uploads=~D dispatches=~D skips1=~D waits=~D wait1=~D phase2=~D phase-ret=~D~%"
            lib:*prof-frames* lib:*prof-finishes* lib:*prof-uploads*
            lib:*prof-dispatches* (aref lib:*prof-dispatch-skipped* 1)
            lib:*prof-waits* (aref lib:*prof-wait-caller-n* 1)
            (aref lib:*prof-phase-count* 2) pr))
  nil)

(prof-test-main)
