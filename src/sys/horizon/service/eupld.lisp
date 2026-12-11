;;;; eupld.lisp - Horizon eupld IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for eupld promoted from service/stubs.

(in-package :sys.horizon.service)

(declaim (type (unsigned-byte 8) *eupld-auto*))

(defparameter *eupld-auto* 0)

(defun eupld-reset ()
  "reset eupld auto-upload flag at boot (services-reset, hooks.lisp)"
  (setq *eupld-auto* 0)
  nil)

(defipc-command "nn::eupld::sf::IControl" 0 "SetUrl"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::eupld::sf::IControl" 1 "ImportCrt"
  rc-ok)

(defipc-command "nn::eupld::sf::IControl" 2 "ImportPki"
  rc-ok)

(defipc-command "nn::eupld::sf::IRequest" 1 "UploadAll"
  rc-ok)

(defipc-command "nn::eupld::sf::IRequest" 2 "UploadSelected"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::eupld::sf::IRequest" 3 "GetUploadStatus"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size)
  rc-ok)

(defipc-command "nn::eupld::sf::IRequest" 4 "CancelUpload"
  rc-ok)

(defipc-command "nn::eupld::sf::IRequest" 5 "GetResult"
  rc-ok)

;;; ---- offline misc/Batch-D service handlers -----------------------------------------------------

(defipc-command "nn::eupld::sf::IControl" 3 "SetAutoUpload"
  :args ((in-raw (bytes #x8 8)))
  (setq *eupld-auto* (if (/= (wr8 in-raw) 0) 1 0))
  rc-ok)

(defipc-command "nn::eupld::sf::IControl" 4 "GetAutoUpload"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *eupld-auto*)
  rc-ok)

(defipc-command "nn::eupld::sf::IRequest" 0 "Initialize"
  :out-handles ((out-handle0 copy))
  (misc-event out-handle0 1))
