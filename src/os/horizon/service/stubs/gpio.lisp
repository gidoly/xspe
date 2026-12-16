;;;; gpio.lisp - the IPC declarations of gpio's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :os.horizon.service)

(defipc-interface "nn::gpio::IManager" :fallback "stub_ok")
(defipc-interface "nn::gpio::IPadSession" :fallback "stub_ok")
