;;;; grcsrv.lisp - the IPC declarations of grcsrv's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :os.horizon.service)

(defipc-interface "nn::grcsrv::IContinuousRecorder" :fallback "stub_ok")
(defipc-interface "nn::grcsrv::IGameMovieTrimmer" :fallback "stub_ok")
(defipc-interface "nn::grcsrv::IGrcService" :services ("grc:c") :fallback "stub_ok")
(defipc-interface "nn::grcsrv::IMovieWriter" :fallback "stub_ok")
(defipc-interface "nn::grcsrv::IOffscreenRecorder" :fallback "stub_ok")
(defipc-interface "nn::grcsrv::IRemoteVideoTransfer" :services ("grc:d") :fallback "stub_ok")

(defipc-command "nn::grcsrv::IContinuousRecorder" 1 "StartRecording"
  :unserved t :nosig t :firmware "4.0.0-20.5.0")
