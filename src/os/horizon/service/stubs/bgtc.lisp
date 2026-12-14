;;;; bgtc.lisp - the IPC declarations of bgtc's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :os.horizon.service)

(defipc-interface "nn::bgtc::IStateControlService" :services ("bgtc:sc") :fallback "stub_ok")
(defipc-interface "nn::bgtc::ITaskService" :services ("bgtc:t") :fallback "stub_ok")

(defipc-command "nn::bgtc::ITaskService" 100 "CreateTaskService"
  :unserved t :nosig t :firmware "0.0.0+")
