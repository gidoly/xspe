;;;; prof.lisp - tests for arch-neutral periodic runtime profiling counters (src/lib/prof.lisp)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :lib)

;; 1. Disabled by default: prof-init with STATS unset leaves profiling off and marks inited
(prof-reset)
(prof-init)
(format t "init-unset: inited=~D enabled=~D~%" *prof-inited* *prof-enabled*)
(prof-enable 0)
(prof-record-finish 0 5000000)
(prof-record-dispatch 4 2 1000000)
(prof-record-dispatch-skip 1)
(prof-record-upload 4096)
(prof-record-wait 3 2500000)
(prof-record-phase 4 750000)
(prof-present 1000000000)
(format t "disabled: frames=~D finishes=~D dispatches=~D uploads=~D waits=~D~%"
        *prof-frames* *prof-finishes* *prof-dispatches* *prof-uploads* *prof-waits*)

;; 2. Enable periodic reporting every 3 presents
(prof-enable 3)
;; First present establishes baseline timestamp
(prof-record-finish 0 1500000)
(prof-record-finish 2 3250000)
(prof-record-dispatch 10 2 500000)
(prof-record-dispatch-skip 1)
(prof-record-dispatch-skip 1)
(prof-record-dispatch-skip 5)
(prof-record-upload 65536)
(prof-record-upload 16384)
(prof-record-wait 1 2000000)
(prof-record-wait 3 500000)
(prof-record-phase 0 1200000)
(prof-record-phase 4 850000)
(prof-present 1000000000)

;; Second present: 16.00 ms frame delta (normal)
(prof-record-finish 0 500000)
(prof-present 1016000000)

;; Third present: 25.00 ms frame delta (slow >20ms) -> triggers automatic report + window reset
(prof-present 1041000000)

;; 3. Verify window reset while total frames preserved
(format t "after-reset: total=~D win=~D finishes=~D uploads=~D waits=~D~%"
        *prof-frames* *prof-win-frames* *prof-finishes* *prof-uploads* *prof-waits*)

;; 4. One more frame (10.50 ms delta from 1041000000 -> 1051500000) + manual report
(prof-record-finish 2 2000000)
(prof-present 1051500000)
(prof-report)

;; 5. Per-phase count/max accumulation, reset, and with-prof-phase macro
(prof-reset)
(prof-enable 0)
(let ((v0 (with-prof-phase (2) (+ 20 22))))
  (format t "with-prof-phase-off: v=~D count=~D max=~D~%"
          v0 (aref *prof-phase-count* 2) (aref *prof-phase-max-ns* 2)))
(prof-enable 1)
(prof-record-phase 2 300000)
(prof-record-phase 2 900000)
(prof-record-phase 2 500000)
(format t "phase-accum: count=~D n=~D max=~D sum=~D~%"
        (aref *prof-phase-count* 2)
        (aref *prof-phase-n* 2)
        (aref *prof-phase-max-ns* 2)
        (aref *prof-phase-ns* 2))
(let ((v1 (with-prof-phase (2) (* 6 7))))
  (format t "with-prof-phase-on: v=~D count=~D~%"
          v1 (aref *prof-phase-count* 2)))
(let ((vv (with-prof-phase-void (2) (values))))
  (format t "with-prof-phase-void-on: v=~S count=~D~%"
          vv (aref *prof-phase-count* 2)))
(prof-reset)
(prof-enable 0)
(let ((vv0 (with-prof-phase-void (2) (values))))
  (format t "with-prof-phase-void-off: v=~S count=~D max=~D~%"
          vv0 (aref *prof-phase-count* 2) (aref *prof-phase-max-ns* 2)))
(format t "phase-after-reset: count=~D max=~D~%"
        (aref *prof-phase-count* 2) (aref *prof-phase-max-ns* 2))
