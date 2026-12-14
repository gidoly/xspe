;;;; bluetoot.lisp - the IPC declarations of bluetooth's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :os.horizon.service)

(defipc-interface "nn::bluetooth::IBluetoothDriver" :fallback "stub_ok")
(defipc-interface "nn::bluetooth::IBluetoothUser" :fallback "stub_ok")

(defipc-command "nn::bluetooth::IBluetoothDriver" 144 "AcquireAudioConnectionStateChangedEvent"
  :unserved t :nosig t :firmware "12.0.0-13.2.1")

(defipc-command "nn::bluetooth::IBluetoothDriver" 145 "GetConnectedAudioDevice"
  :unserved t :nosig t :firmware "12.0.0-13.2.1")
