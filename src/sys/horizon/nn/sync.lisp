;;;; sync.lisp - libc++ steady_clock, system_clock and this_thread::sleep_for hooks.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/nn/sync.c and its hooks.hook's sync family ([SCARLETNX]).
;;;;
;;;; steady_clock::now answers monotonic nanoseconds on the guest clock
;;;; (clock-now * 1000). system_clock::now answers microseconds since 1970
;;;; (the host clock on host threads, or +time-deterministic-epoch+ plus
;;;; clock-now when deterministic). this_thread::sleep_for sleeps off the
;;;; core for the duration's nanoseconds. UNVERIFIED.

(in-package :sys.horizon.nn)

(defhook sync-sleep-for "_ZNSt3__111this_thread9sleep_forERKNS_6chrono8durationIxNS_5ratioILl1ELl1000000000EEEEE"
  :family sync :ret :void :args ((duration :addr))
  (let ((ns (sext 64 (wr64 duration))))
    (declare (type (signed-byte 64) ns))
    (when (> ns 0)
      (hook-block cpu wait-sleep 0 (ns-usec ns)))))

(defhook sync-steady-now "_ZNSt3__16chrono12steady_clock3nowEv"
  :family sync :ret :i64 :args ()
  (wrap 64 (* (clock-now) 1000)))

(defhook sync-system-now "_ZNSt3__16chrono12system_clock3nowEv"
  :family sync :ret :i64 :args ()
  (if (sched-host-mode-p)
      (host-time-usec 1)
      (wrap 64 (+ (* +time-deterministic-epoch+ 1000000) (clock-now)))))
