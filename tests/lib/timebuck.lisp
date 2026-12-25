;;;; timebuck.lisp - tests for declarative opt-in subsystem time buckets (src/lib/timebuck.lisp)
;;;; SPDX-License-Identifier: GPL-3.0-or-later

(in-package :lib)

;; 1. Disabled by default: STATS_TIME unset -> off, zero clock reads, zero summary output
(time-buckets-reset)
(let ((clk0 core::*dev-now-ns*))
  (time-buckets-start)
  (let ((v0 (with-time-bucket (:cpu) (+ 20 22))))
    (with-time-bucket-void (:draw) (values))
    (let ((v1 (with-time-bucket-id (+tb-audio+) (* 3 7))))
      (time-buckets-finish)
      (time-buckets-summary)
      (format t "off-default: inited=~D enabled=~D active=~D probes=~D clk-delta=~D v0=~D v1=~D~%"
              *tb-inited* *tb-enabled* *tb-active* *tb-probes* (- core::*dev-now-ns* clk0) v0 v1))))

;; 2. Explicit --stats-time 0 via host setting: stays off, emits nothing
(time-buckets-reset)
(setf (gethash "STATS_TIME" core::*ref-host-settings*) "0")
(let ((clk0 core::*dev-now-ns*))
  (time-buckets-start)
  (with-time-bucket-void (:wait) (values))
  (time-buckets-finish)
  (time-buckets-summary)
  (format t "off-zero: inited=~D enabled=~D probes=~D clk-delta=~D~%"
          *tb-inited* *tb-enabled* *tb-probes* (- core::*dev-now-ns* clk0)))

;; 3. Invalid --stats-time value: warns with offending value and falls back to 0
(time-buckets-reset)
(setf (gethash "STATS_TIME" core::*ref-host-settings*) "x")
(let ((clk0 core::*dev-now-ns*))
  (time-buckets-start)
  (with-time-bucket-void (:cpu) (values))
  (time-buckets-finish)
  (time-buckets-summary)
  (format t "invalid-val: inited=~D enabled=~D probes=~D clk-delta=~D~%"
          *tb-inited* *tb-enabled* *tb-probes* (- core::*dev-now-ns* clk0)))

;; 4. Explicit --stats-time 1 via host setting: calibrates probe overhead, accounts exclusive
;;    nested buckets, elides same-bucket re-entry, and prints one crisp summary line with counts.
(time-buckets-reset)
(setf (gethash "STATS_TIME" core::*ref-host-settings*) "1")
(setq core::*dev-now-ns* 0)
(time-buckets-start)
;; Verify exclusive nesting & same-bucket elision:
;;   cpu -> (translate, step -> dev-exit -> draw -> nested draw [elided!]) -> cpu
;;   plus media, audio, present, wait, and unattributed other work.
(with-time-bucket-void (:cpu)
  (host-dev-now-ns)
  (with-time-bucket-void (:translate) (host-dev-now-ns))
  (with-time-bucket-void (:step)
    (host-dev-now-ns)
    (with-time-bucket-void (:rsp) (host-dev-now-ns))
    (with-time-bucket-void (:dev-exit)
      (with-time-bucket-void (:draw)
        ;; nested same-bucket call must NOT add probes or extra clock reads
        (let ((p-before *tb-probes*)
              (c-before (aref *tb-calls* +tb-draw+)))
          (let ((r (with-time-bucket (:draw)
                     (host-dev-now-ns)
                     99)))
            (unless (and (= r 99) (= *tb-probes* p-before) (= (aref *tb-calls* +tb-draw+) c-before))
              (error "lib_timebuck: same-bucket elision failed (r=~D probes=~D vs ~D)" r *tb-probes* p-before))))))))
(with-time-bucket-void (:media) (host-dev-now-ns))
(with-time-bucket-id (+tb-audio+) (host-dev-now-ns))
(with-time-bucket-void (:present) (host-dev-now-ns))
(with-time-bucket-void (:wait) (host-dev-now-ns))
;; +tb-none+ must not switch or add probes
(let ((p-before *tb-probes*))
  (with-time-bucket-id (+tb-none+) 7)
  (unless (= *tb-probes* p-before)
    (error "lib_timebuck: +tb-none+ unexpectedly probed")))
(time-buckets-finish)

;; Verify exclusive buckets sum exactly to total-ns and all 10 buckets + counts + probe overhead are non-zero
(let ((sum 0))
  (dotimes (i +tb-count+)
    (setq sum (+ sum (aref *tb-ns* i))))
  (unless (= sum *tb-total-ns*)
    (error "lib_timebuck: exclusive sum ~D /= total ~D" sum *tb-total-ns*))
  (unless (and (> *tb-probe-ns-x10* 0) (> *tb-probes* 0) (> (time-buckets-probe-ns) 0))
    (error "lib_timebuck: self-measured probe overhead missing"))
  (dotimes (i +tb-count+)
    (unless (and (> (aref *tb-ns* i) 0) (> (aref *tb-calls* i) 0))
      (error "lib_timebuck: bucket ~D had zero time or calls" i)))
  (format t "on-check: sum==total=~D probes=~D probe-ns-x10=~D~%"
          *tb-total-ns* *tb-probes* *tb-probe-ns-x10*))
(time-buckets-summary)

;; 5. Reset restores clean disabled state
(remhash "STATS_TIME" core::*ref-host-settings*)
(time-buckets-reset)
(format t "after-reset: enabled=~D active=~D probes=~D cpu=~D~%"
        *tb-enabled* *tb-active* *tb-probes* (aref *tb-ns* +tb-cpu+))
