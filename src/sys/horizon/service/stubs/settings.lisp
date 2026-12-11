;;;; settings.lisp - the IPC declarations of settings's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::settings::IFactorySettingsServer" :services ("set:cal") :fallback "stub_ok")
(defipc-interface "nn::settings::IFirmwareDebugSettingsServer" :services ("set:fd") :fallback "stub_ok")
(defipc-interface "nn::settings::ISettingsItemKeyIterator" :fallback "stub_ok")

(defipc-command "nn::settings::ISystemSettingsServer" 119 "NeedsToUpdateHeadphoneVolume"
  :unserved t :nosig t :firmware "3.0.0-14.1.2")
