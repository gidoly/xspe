;;;; grcsrv.lisp - the IPC declarations of grcsrv's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::grcsrv::IContinuousRecorder" :fallback "stub_ok")
(defipc-interface "nn::grcsrv::IGameMovieTrimmer" :fallback "stub_ok")
(defipc-interface "nn::grcsrv::IGrcService" :services ("grc:c") :fallback "stub_ok")
(defipc-interface "nn::grcsrv::IMovieWriter" :fallback "stub_ok")
(defipc-interface "nn::grcsrv::IOffscreenRecorder" :fallback "stub_ok")
(defipc-interface "nn::grcsrv::IRemoteVideoTransfer" :services ("grc:d") :fallback "stub_ok")

(defipc-command "nn::grcsrv::IContinuousRecorder" 1 "StartRecording"
  :unserved t :nosig t :firmware "4.0.0-20.5.0")

(defipc-command "nn::grcsrv::IContinuousRecorder" 2 "StopRecording"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IContinuousRecorder" 4 "UpdateRecordingStartTick"
  :unserved t :firmware "17.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IContinuousRecorder" 5 "Cmd5"
  :args ((in-raw (bytes #x20 8)))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IContinuousRecorder" 10 "GetNotFlushingEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IContinuousRecorder" 11 "StartFlush"
  :buffers ((buf0 #x15))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IContinuousRecorder" 12 "CancelFlush"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IContinuousRecorder" 13 "ResetFlushTime"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IContinuousRecorder" 14 "StartFlushWithEvent"
  :buffers ((buf0 #x15))
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IGameMovieTrimmer" 1 "BeginTrim"
  :args ((in-raw (bytes #x48 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IGameMovieTrimmer" 2 "EndTrim"
  :outs ((out-raw (bytes #x40 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IGameMovieTrimmer" 10 "GetNotTrimmingEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IGameMovieTrimmer" 20 "SetThumbnailRgba"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x45))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IGameMovieTrimmer" 21 "Cmd21"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x45))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IGrcService" 1 "OpenContinuousRecorder"
  :args ((in-raw (bytes #x28 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::grcsrv::IContinuousRecorder"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IGrcService" 2 "OpenGameMovieTrimmer"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::grcsrv::IGameMovieTrimmer"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IGrcService" 3 "OpenOffscreenRecorder"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::grcsrv::IOffscreenRecorder"))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IGrcService" 10 "Cmd10"
  :args ((in-raw (bytes #x20 8)))
  :out-objects ((out-obj0 "nn::grcsrv::IContinuousRecorder"))
  :unserved t :firmware "18.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IGrcService" 101 "CreateMovieMaker"
  :args ((in-raw (bytes #x18 8)))
  :out-objects ((out-obj0 "nn::grcsrv::IMovieMaker"))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IGrcService" 110 "Cmd110"
  :args ((in-raw (bytes #x20 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::grcsrv::IMovieWriter"))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IGrcService" 9903 "SetOffscreenRecordingMarker"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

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

(defipc-command "nn::grcsrv::IOffscreenRecorder" 201 "CreateOffscreenLayer"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::grcsrv::IOffscreenRecorder" 202 "DestroyOffscreenLayer"
  :args ((in-raw (bytes #x8 8)))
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
