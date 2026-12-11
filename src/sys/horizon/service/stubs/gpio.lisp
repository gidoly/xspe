;;;; gpio.lisp - the IPC declarations of gpio's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::gpio::IManager" :fallback "stub_ok")
(defipc-interface "nn::gpio::IPadSession" :fallback "stub_ok")

(defipc-command "nn::gpio::IManager" 3 "IsWakeEventActiveDeprecated"
  :unserved t :nosig t :firmware "IsWakeEventActive 1.0.0-4.1.0; IsWakeEventActiveDeprecated 5.0.0-6.2.0")

(defipc-command "nn::gpio::IManager" 4 "GetWakeEventActiveFlagSetDeprecated"
  :unserved t :nosig t :firmware "GetWakeEventActiveFlagSet 1.0.0-4.1.0; GetWakeEventActiveFlagSetDeprecated 5.0.0-6.2.0")

(defipc-command "nn::gpio::IManager" 5 "SetWakeEventActiveFlagSetForDebugDeprecated"
  :unserved t :nosig t :firmware "SetWakeEventActiveFlagSetForDebug 1.0.0-4.1.0; SetWakeEventActiveFlagSetForDebugDeprecated 5.0.0-6.2.0")

(defipc-command "nn::gpio::IPadSession" 6 "GetInterruptStatus"
  :unserved t :nosig t :firmware "1.0.0-16.1.0")

(defipc-command "nn::gpio::IPadSession" 7 "ClearInterruptStatus"
  :unserved t :nosig t :firmware "1.0.0-16.1.0")
