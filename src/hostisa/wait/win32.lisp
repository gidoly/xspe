;;;; win32.lisp - the Win32 deadline wait (XSPE_WAIT_HOST=native on Windows), as a command ISA.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; docs/hostisa.md, "The deadline wait". tools/ctil/resolute/win32/framewait.h: CreateWaitableTimerExW with
;;;; CREATE_WAITABLE_TIMER_HIGH_RESOLUTION and WaitForMultipleObjectsEx (falling back cleanly to CreateWaitableTimerW
;;;; + timeBeginPeriod(1), or refusing by name on stderr and disabling the table if no timer can be created).
;;;; Measured on live Windows 11 (10.0.26300, AMD Ryzen 7 9800X3D, QPC 10 MHz, 2026-12-16, 200 samples of 4.7 ms):
;;;; median 314,000 ns, p99 498,200 ns, 0 early.

(in-package :isel)

(defhostisa wait-win32 :row ("XSPE_WAIT_HOST" "native"))

;; the frame's one wait: its lateness past the deadline (median, p99), ns
(defhostcmd wait-win32 mux-wait :kind :wait :on :kernel :late 314000 :p99 498200)
