;;;; sched.lisp - tests for run-until-frame-end (src/lib/sched.lisp)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :lib)

(let ((stop 0) (frame-done 0) (insns 0) (insn-limit 0) (frames 0) (frame-limit 0) (ended 0))
  ;; 1. Normal frame completion without frame-limit leaves stop = 0
  (run-until-frame-end (stop frame-done insns insn-limit frames frame-limit)
      (progn
        (setq insns (+ insns 1))
        (when (= insns 3) (setq frame-done 1 frames (+ frames 1))))
    (setq ended (+ ended 1)))
  (format t "normal: stop=~D fd=~D insns=~D frames=~D ended=~D~%" stop frame-done insns frames ended)

  ;; 2. Reaching frame-limit when stop = 0 sets stop = 1
  (setq stop 0 frame-done 0 insns 0 insn-limit 0 frames 0 frame-limit 1 ended 0)
  (run-until-frame-end (stop frame-done insns insn-limit frames frame-limit)
      (progn
        (setq insns (+ insns 1))
        (when (= insns 2) (setq frame-done 1 frames (+ frames 1))))
    (setq ended (+ ended 1)))
  (format t "frame-limit: stop=~D fd=~D insns=~D frames=~D ended=~D~%" stop frame-done insns frames ended)

  ;; 3. Reaching insn-limit sets stop = 1 and does not run at-frame-end
  (setq stop 0 frame-done 0 insns 0 insn-limit 4 frames 0 frame-limit 0 ended 0)
  (run-until-frame-end (stop frame-done insns insn-limit frames frame-limit)
      (setq insns (+ insns 1))
    (setq ended (+ ended 1)))
  (format t "insn-limit: stop=~D fd=~D insns=~D frames=~D ended=~D~%" stop frame-done insns frames ended)

  ;; 4. Fault/exit stop code set in step is preserved even when frames >= frame-limit
  (setq stop 0 frame-done 0 insns 0 insn-limit 0 frames 1 frame-limit 1 ended 0)
  (run-until-frame-end (stop frame-done insns insn-limit frames frame-limit)
      (progn
        (setq insns (+ insns 1) stop 2)
        (return))
    (setq ended (+ ended 1)))
  (format t "fault-preserved: stop=~D fd=~D insns=~D frames=~D ended=~D~%" stop frame-done insns frames ended)

  ;; 5. Exit stop code set in at-frame-end is preserved even when frames >= frame-limit
  (setq stop 0 frame-done 0 insns 0 insn-limit 0 frames 0 frame-limit 1 ended 0)
  (run-until-frame-end (stop frame-done insns insn-limit frames frame-limit)
      (progn
        (setq insns (+ insns 1) frame-done 1 frames (+ frames 1)))
    (setq ended (+ ended 1) stop 3))
  (format t "exit-preserved: stop=~D fd=~D insns=~D frames=~D ended=~D~%" stop frame-done insns frames ended))
