;;;; nt_raw.lisp - raw Windows NT sync and wait calls (ntdll.dll, XSPE_SYNC_HOST=nt_raw / XSPE_WAIT_HOST=nt_raw).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Direct ntdll.dll exports bypassing kernel32/kernelbase wrappers (tools/ctil/resolute/win32/nt_raw.h,
;;;; tested by tests/hostisa/nt_raw.c, #3645):
;;;;   - NtWaitForMultipleObjects (scheduler per-slot semaphore waits in win32.c with clean fallback to
;;;;     CONDITION_VARIABLE when unavailable or on error, atomic kernel WAIT_ANY / WAIT_ALL multi-object
;;;;     syncpoint waits, and frame wait);
;;;;   - NtAlertThreadByThreadId / NtWaitForAlertByThreadId (Windows 8+ per-thread alert helpers exposed
;;;;     in nt_raw.h and tested by hostisa_nt_raw).
;;;;
;;;; Measured on live Windows 11 x86-64 via `hostisa_nt_raw --bench` and
;;;; `hostisa_framewait_win32_nt_raw` (median / p99 in ns).

(in-package :isel)

(defhostisa sync-nt-raw :row ("XSPE_SYNC_HOST" "nt_raw"))

;; uncontended no-sleep NtWaitForMultipleObjects on a signaled event, ns (measured: med 300, p99 700)
(defhostcmd sync-nt-raw nosleep :kind :wait :on :kernel :cost (:cpu 300 :p99 700))

;; cross-thread wake via NtAlertThreadByThreadId / NtWaitForAlertByThreadId, ns (measured: med 2000, p99 6900)
(defhostcmd sync-nt-raw alert-wake :kind :wait :on :kernel :cost (:cpu 2000 :p99 6900))

;; cross-thread wake on NtWaitForMultipleObjects wait-any (4 objects), ns (measured: med 2100, p99 5800)
(defhostcmd sync-nt-raw wait-any :kind :wait :on :kernel :cost (:cpu 2100 :p99 5800))

;; cross-thread wake on NtWaitForMultipleObjects atomic wait-all (4 objects), ns (measured: med 2600, p99 9300)
(defhostcmd sync-nt-raw wait-all :kind :wait :on :kernel :cost (:cpu 2600 :p99 9300))

;; 1 ms deadline timeout lateness (median, slowest/p99), ns (measured: med 7800, slowest 19500)
(defhostcmd sync-nt-raw mux-wait :kind :wait :on :kernel :late 7800 :p99 19500)

(defhostisa wait-nt-raw :row ("XSPE_WAIT_HOST" "nt_raw"))

;; the frame's one wait via NtWaitForMultipleObjects + waitable timer: lateness (median, slowest/p99), ns
(defhostcmd wait-nt-raw mux-wait :kind :wait :on :kernel :late 7800 :p99 19500)
