;;;; clkrst.lisp - the IPC declarations of clkrst's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :os.horizon.service)

(defipc-interface "nn::clkrst::IArbitrationManager" :services ("clkrst:a") :fallback "stub_ok")
(defipc-interface "nn::clkrst::IClkrstManager" :fallback "stub_ok")
(defipc-interface "nn::clkrst::IClkrstSession" :fallback "stub_ok")
(defipc-interface "nn::clkrst::IImmediateManager" :fallback "stub_ok")
