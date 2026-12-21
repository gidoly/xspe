;;;; prof.lisp - tests for presenter profiling hooks (src/present/frame.lisp)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :present)

(defun prof-test-main ()
  ;; 1. Disabled by default: hooks are no-ops and emit zero output
  (lib:prof-reset)
  (lib:prof-enable 0)
  (maybe-prof-finish-void 0 nil)
  (maybe-prof-upload 8192)
  (maybe-prof-present 0)
  (format t "disabled: frames=~D finishes=~D uploads=~D bytes=~D~%"
          lib:*prof-frames* lib:*prof-finishes* lib:*prof-uploads* lib:*prof-upload-bytes*)

  ;; 2. Enable periodic report every 2 frames
  (lib:prof-enable 2)
  (maybe-prof-finish-void 0 nil)
  (maybe-prof-present 0)
  (maybe-prof-finish-void 0 nil)
  (maybe-prof-upload 4096)
  (maybe-prof-upload 2048)
  (maybe-prof-present 0)
  (format t "after-report: total=~D win=~D finishes=~D uploads=~D~%"
          lib:*prof-frames* lib:*prof-win-frames* lib:*prof-finishes* lib:*prof-uploads*)

  ;; 3. Disable again: no output, counters unchanged
  (lib:prof-enable 0)
  (maybe-prof-finish-void 0 nil)
  (maybe-prof-upload 1024)
  (maybe-prof-present 0)
  (format t "after-disable: total=~D finishes=~D uploads=~D~%"
          lib:*prof-frames* lib:*prof-finishes* lib:*prof-uploads*)
  nil)

(prof-test-main)
