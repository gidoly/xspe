;;;; ndrm.lisp - the IPC declarations of ndrm's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::ndrm::low::detail::INdrmLowAdminInterface" :services ("ndrm:la") :fallback "stub_ok")
(defipc-interface "nn::ndrm::low::detail::INdrmLowUserInterface" :services ("ndrm:lu") :fallback "stub_ok")

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 8003 "Cmd8003"
  :unserved t :nosig t :firmware "13.0.0-13.2.1")
