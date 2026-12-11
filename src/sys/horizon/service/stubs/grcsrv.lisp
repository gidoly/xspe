;;;; grcsrv.lisp - the IPC declarations of grcsrv's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::grcsrv::IMovieWriter" :fallback "stub_ok")
(defipc-interface "nn::grcsrv::IRemoteVideoTransfer" :services ("grc:d") :fallback "stub_ok")

(defipc-command "nn::grcsrv::IContinuousRecorder" 1 "StartRecording"
  :unserved t :nosig t :firmware "4.0.0-20.5.0")

(defipc-command "nn::grcsrv::IContinuousRecorder" 5 "Cmd5"
  :args ((in-raw (bytes #x20 8)))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IGameMovieTrimmer" 21 "Cmd21"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x45))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IGrcService" 110 "Cmd110"
  :args ((in-raw (bytes #x20 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::grcsrv::IMovieWriter"))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IMovieWriter" 0 "Cmd0"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IMovieWriter" 10 "Cmd10"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IMovieWriter" 20 "Cmd20"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IMovieWriter" 100 "Cmd100"
  :args ((in-raw (bytes #x80 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IMovieWriter" 110 "Cmd110"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IMovieWriter" 120 "Cmd120"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IMovieWriter" 130 "Cmd130"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :outs ((out-raw (bytes #x20 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IRemoteVideoTransfer" 1 "Initialize"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IRemoteVideoTransfer" 2 "Transfer"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IRemoteVideoTransfer" 3 "Cmd3"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "14.0.0+" :layout "ns1/23.0.1")
