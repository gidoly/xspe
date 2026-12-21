;;;; grcsrv.lisp - Horizon grcsrv IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Stateful movie writer and remote video transfer tracking for grcsrv.

(in-package :os.horizon.service)

(declaim (type (unsigned-byte 8) *grc-writer-active* *grc-transfer-init*))
(defparameter *grc-writer-active* 0)
(defparameter *grc-transfer-init* 0)

(defun grcsrv-reset ()
  "reset grcsrv HLE state at boot (services-reset, hooks.lisp)"
  (setq *grc-writer-active* 0 *grc-transfer-init* 0)
  nil)

(defipc-interface "nn::grcsrv::IMovieWriter" :prefix "si-grcsr-imoviewrit" :fallback "stub_ok")
(defipc-interface "nn::grcsrv::IRemoteVideoTransfer" :prefix "si-grcsr-iremotevid" :services ("grc:d") :fallback "stub_ok")

(defipc-command "nn::grcsrv::IContinuousRecorder" 5 "Cmd5"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::grcsrv::IGameMovieTrimmer" 21 "Cmd21"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x45))
  rc-ok)

(defipc-command "nn::grcsrv::IGrcService" 110 "Cmd110"
  :args ((in-raw (bytes #x20 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::grcsrv::IMovieWriter"))
  (sysmisc-give out-obj0 "nn::grcsrv::IMovieWriter"))

(defipc-command "nn::grcsrv::IMovieWriter" 0 "Cmd0"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::grcsrv::IMovieWriter" 10 "Cmd10"
  (setq *grc-writer-active* 1) rc-ok)

(defipc-command "nn::grcsrv::IMovieWriter" 20 "Cmd20"
  (setq *grc-writer-active* 0) rc-ok)

(defipc-command "nn::grcsrv::IMovieWriter" 100 "Cmd100"
  :args ((in-raw (bytes #x80 8)))
  rc-ok)

(defipc-command "nn::grcsrv::IMovieWriter" 110 "Cmd110"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::grcsrv::IMovieWriter" 120 "Cmd120"
  (setq *grc-writer-active* 0) rc-ok)

(defipc-command "nn::grcsrv::IMovieWriter" 130 "Cmd130"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::grcsrv::IRemoteVideoTransfer" 1 "Initialize"
  (setq *grc-transfer-init* 1) rc-ok)

(defipc-command "nn::grcsrv::IRemoteVideoTransfer" 2 "Transfer"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::grcsrv::IRemoteVideoTransfer" 3 "Cmd3"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *grc-transfer-init*) rc-ok)
