;;;; eupld.lisp - Horizon eupld IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for eupld promoted from service/stubs.

(in-package :sys.horizon.service)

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
