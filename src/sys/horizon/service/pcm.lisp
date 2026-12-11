;;;; pcm.lisp - Horizon pcm IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for pcm promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::pcm::IManager" 0 "IsSupported"
  rc-ok)

(defipc-command "nn::pcm::IManager" 1 "ReadCurrentPower"
  rc-ok)

(defipc-command "nn::pcm::IManager" 2 "IsServiceEnabled"
  rc-ok)

(defipc-command "nn::pcm::IManager" 3 "ReadCurrentVoltage"
  rc-ok)
