;;;; nv.lisp - the IPC declarations of nv's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nv::MemoryProfiler::IMemoryProfiler" :fallback "stub_ok")
(defipc-interface "nv::gemcontrol::INvGemControl" :services ("nvgem:c") :fallback "stub_ok")
(defipc-interface "nv::gemcoredump::INvGemCoreDump" :services ("nvgem:cd") :fallback "stub_ok")

(defipc-command "nv::MemoryProfiler::IMemoryProfiler" 0 "Open_2"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nv::MemoryProfiler::IMemoryProfiler" 1 "GetPid"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nv::gemcontrol::INvGemControl" 5 "GetAruid"
  :unserved t :nosig t :firmware "1.0.0-4.1.0")

(defipc-command "nv::gemcoredump::INvGemCoreDump" 2 "ReadNextBlock"
  :unserved t :nosig t :firmware "1.0.0-8.1.0")
