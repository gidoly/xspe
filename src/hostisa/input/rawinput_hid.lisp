;;;; rawinput_hid.lisp - the input host XSPE_INPUT_HOST=rawinput_hid (tools/ctil/resolute/win32/hidraw.c):
;;;; WM_INPUT (RIM_TYPEKEYBOARD, RIM_TYPEMOUSE, RIM_TYPEHID) on win_raw's pump thread, parsed with hidparse
;;;; (HidP_GetCaps, HidP_GetButtonCaps, HidP_GetValueCaps, HidP_GetUsages, HidP_GetUsageValue); forced:
;;;; WM_INPUT arrives on the thread that owns window 0.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; docs/hostisa.md, "Input back ends". The pump's calls as commands; :delivers what reaches the guest side
;;;; (hidsolve, src/lib/hidpath.lisp: (device :form :stream|:events|:sample :encoding :by CALL :cost (:ops N)));
;;;; :thread (:forced WAY) where the platform runs it. Costs marked estimate are not measured.

(in-package :isel)

(defhostisa input-rawinput-hid :row ("XSPE_INPUT_HOST" "rawinput_hid") :pump hidb-pump :events 2
  :thread (:forced :helper)
  :delivers ((keyboard :form :events :encoding :pc-set1 :by get-raw-input-data :cost (:ops 6))
             (pointer :form :events :encoding :abstract :by get-raw-input-data :cost (:ops 6))
             (pad :form :stream :encoding :hid-report :by get-raw-input-data :cost (:ops 20))))

;; WM_INPUT handler on win_raw pump thread: GetRawInputData + HidP_GetUsages / HidP_GetUsageValue
(defhostcmd input-rawinput-hid get-raw-input-data :kind :issue :cost (:cpu 3000 :p99 10000))  ; estimate
(defhostcmd input-rawinput-hid hidp-parse :kind :issue :cost (:cpu 1500 :p99 5000))           ; estimate
;; measured on Windows (QPC, 10000 samples): hidb_pump is empty + seqlock snapshot read <= 100 ns p99
(defhostcmd input-rawinput-hid hidb-pump :kind :poll :cost (:cpu 50 :p99 100))
