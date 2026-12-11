;;;; btm.lisp - the IPC declarations of btm's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::btm::IBtm" :fallback "stub_ok")
(defipc-interface "nn::btm::IBtmDebug" :services ("btm:dbg") :fallback "stub_ok")
(defipc-interface "nn::btm::IBtmSystem" :services ("btm:sys") :fallback "stub_ok")
(defipc-interface "nn::btm::IBtmSystemCore" :fallback "stub_ok")

(defipc-command "nn::btm::IBtm" 6 "SetBluetoothMode"
  :unserved t :nosig t :firmware "1.0.0-8.1.1")

(defipc-command "nn::btm::IBtm" 112 "Cmd112"
  :unserved t :nosig t :firmware "14.0.0-14.1.2")

(defipc-command "nn::btm::IBtm" 113 "Cmd113"
  :unserved t :nosig t :firmware "14.0.0-14.1.2")
