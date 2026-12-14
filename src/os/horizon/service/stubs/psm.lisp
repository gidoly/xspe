;;;; psm.lisp - the IPC declarations of psm's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :os.horizon.service)

(defipc-interface "nn::psm::IPsmManufactureServer" :services ("psm:manu") :fallback "stub_ok")

(defipc-command "nn::psm::IPsmServer" 21 "Cmd21"
  :unserved t :nosig t :firmware "19.0.0-19.0.1")
