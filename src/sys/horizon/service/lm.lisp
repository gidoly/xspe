;;;; lm.lisp - Horizon lm IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for lm promoted from service/stubs.

(in-package :sys.horizon.service)

(declaim
  (type (unsigned-byte 32) *si-lm-dest*)
)

(defparameter *si-lm-dest* 0)

(defun lm-reset ()
  "reset lm batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *si-lm-dest* 0)
  nil)

(defipc-command "nn::lm::ILogger" 1 "SetDestination"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-lm-dest* (wr32 in-raw)) rc-ok)

(defipc-command "nn::lm::ILogger" 2 "TransmitHashedLog"
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::lm::ILogger" 3 "DevNotify"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x21))
  rc-ok)
