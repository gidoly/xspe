;;;; rawinput_hid_xinput.lisp - the input host XSPE_INPUT_HOST=rawinput_hid_xinput (win32/hidraw.c + hidxinput.c):
;;;; Win32 Raw Input (keyboard, mouse, non-XInput USB/BT HID gamepads via hidparse) on win_raw's pump thread,
;;;; composed with XInput polling for Xbox pads in slots 0..3.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; docs/hostisa.md, "Input back ends". The pump's calls as commands; :delivers what reaches the guest side
;;;; (hidsolve, src/lib/hidpath.lisp: (device :form :stream|:events|:sample :encoding :by CALL :cost (:ops N)));
;;;; :thread (:forced WAY) where the platform runs it. Costs marked estimate are not measured.

(in-package :isel)

(defhostisa input-rawinput-hid-xinput :row ("XSPE_INPUT_HOST" "rawinput_hid_xinput") :pump hidb-pump :events 2
  :thread (:forced :helper)
  :delivers ((keyboard :form :events :encoding :pc-set1 :by get-raw-input-data :cost (:ops 6))
             (pointer :form :events :encoding :abstract :by get-raw-input-data :cost (:ops 6))
             (pad :form :stream :encoding :hid-report :by get-raw-input-data :cost (:ops 20))
             (pad :form :sample :encoding :abstract :by xinput-get-state :cost (:ops 12))))

(defhostcmd input-rawinput-hid-xinput get-raw-input-data :kind :issue :cost (:cpu 3000 :p99 10000))  ; estimate
(defhostcmd input-rawinput-hid-xinput hidp-parse :kind :issue :cost (:cpu 1500 :p99 5000))           ; estimate
;; measured on Windows (QPC, 10000 samples): XInputGetState 1 slot p50=13200 ns, p99=40800 ns
(defhostcmd input-rawinput-hid-xinput xinput-get-state :kind :poll :cost (:cpu 13200 :p99 40800))
;; hidb_pump polls active XInput slots (unplugged slots throttled to 250 ms) + seqlock read for HID pads
(defhostcmd input-rawinput-hid-xinput hidb-pump :kind :poll :cost (:cpu 13250 :p99 40900)
  :splits ((xinput-get-state)))
