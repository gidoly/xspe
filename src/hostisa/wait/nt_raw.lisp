;;;; nt_raw.lisp - raw Windows NT sync and wait calls (ntdll.dll, XSPE_SYNC_HOST=nt_raw / XSPE_WAIT_HOST=nt_raw).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Direct ntdll.dll exports bypassing kernel32/kernelbase wrappers (tools/ctil/resolute/win32/nt_raw.h,
;;;; tested by tests/hostisa/nt_raw.c, #3645):
;;;;   - NtAlertThreadByThreadId / NtWaitForAlertByThreadId (Windows 8+ per-thread alert wake; clean
;;;;     fallback to CONDITION_VARIABLE when absent on older Windows);
;;;;   - NtWaitForMultipleObjects (atomic kernel WAIT_ANY / WAIT_ALL multi-object wait and frame wait).
;;;;
;;;; Declared initial estimates (ns; pending live Windows --bench measurement via tests/hostisa/nt_raw.c
;;;; to override with measured median/p99 rows).

(in-package :isel)

(defhostisa sync-nt-raw :row ("XSPE_SYNC_HOST" "nt_raw"))

;; uncontended no-sleep NtWaitForMultipleObjects on a signaled event, ns
(defhostcmd sync-nt-raw nosleep :kind :wait :on :kernel :cost (:cpu 600 :p99 900))

;; cross-thread wake via NtAlertThreadByThreadId / NtWaitForAlertByThreadId, ns
(defhostcmd sync-nt-raw alert-wake :kind :wait :on :kernel :cost (:cpu 1800 :p99 3500))

;; cross-thread wake on NtWaitForMultipleObjects wait-any (1..N objects), ns
(defhostcmd sync-nt-raw wait-any :kind :wait :on :kernel :cost (:cpu 2000 :p99 4000))

;; cross-thread wake on NtWaitForMultipleObjects atomic wait-all (4 objects), ns
(defhostcmd sync-nt-raw wait-all :kind :wait :on :kernel :cost (:cpu 2200 :p99 4400))

;; 1 ms deadline timeout lateness (median, p99), ns
(defhostcmd sync-nt-raw mux-wait :kind :wait :on :kernel :late 314000 :p99 498200)

(defhostisa wait-nt-raw :row ("XSPE_WAIT_HOST" "nt_raw"))

;; the frame's one wait via NtWaitForMultipleObjects + waitable timer: lateness (median, p99), ns
(defhostcmd wait-nt-raw mux-wait :kind :wait :on :kernel :late 314000 :p99 498200)
