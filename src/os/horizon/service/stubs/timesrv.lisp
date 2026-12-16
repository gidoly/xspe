;;;; timesrv.lisp - the IPC declarations of timesrv's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :os.horizon.service)

(defipc-interface "nn::timesrv::detail::service::IAlarmService" :services ("time:al") :fallback "stub_ok")
(defipc-interface "nn::timesrv::detail::service::IPowerStateRequestHandler" :services ("time:p") :fallback "stub_ok")
(defipc-interface "nn::timesrv::detail::service::ISteadyClockAlarm" :fallback "stub_ok")
(defipc-interface "nn::timesrv::detail::service::ITimeServiceManager" :services ("time:m") :fallback "stub_ok")
