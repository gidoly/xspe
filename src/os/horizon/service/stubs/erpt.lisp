;;;; erpt.lisp - the IPC declarations of erpt's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :os.horizon.service)

(defipc-interface "nn::erpt::sf::IAttachment" :fallback "stub_ok")
(defipc-interface "nn::erpt::sf::IContext" :fallback "stub_ok")
(defipc-interface "nn::erpt::sf::IManager" :fallback "stub_ok")
(defipc-interface "nn::erpt::sf::IReport" :fallback "stub_ok")
(defipc-interface "nn::erpt::sf::ISession" :services ("erpt:r") :fallback "stub_ok")

(defipc-command "nn::erpt::sf::IContext" 4 "UpdatePowerOnTime"
  :unserved t :nosig t :firmware "3.0.0-11.0.1")

(defipc-command "nn::erpt::sf::IManager" 5 "GetAttachmentList"
  :unserved t :nosig t :firmware "8.0.0-19.0.1")
