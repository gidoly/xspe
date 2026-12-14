;;;; visrv.lisp - the IPC declarations of visrv's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :os.horizon.service)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 2210 "SetLayerPositionAndSize"
  :unserved t :nosig t :firmware "11.0.0-11.0.1")

(defipc-command "nn::visrv::sf::ISystemDisplayService" 2312 "CreateStrayLayer"
  :unserved t :nosig t :firmware "1.0.0-6.2.0")
