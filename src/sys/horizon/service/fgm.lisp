;;;; fgm.lisp - Horizon fgm IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for fgm promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::fgm::sf::IDebugger" 0 "Initialize_3"
  rc-ok)

(defipc-command "nn::fgm::sf::IDebugger" 1 "Read"
  rc-ok)

(defipc-command "nn::fgm::sf::IDebugger" 2 "Cancel_2"
  rc-ok)

(defipc-command "nn::fgm::sf::IRequest" 0 "Initialize_2"
  rc-ok)

(defipc-command "nn::fgm::sf::IRequest" 1 "Set"
  rc-ok)

(defipc-command "nn::fgm::sf::IRequest" 2 "Get"
  rc-ok)

(defipc-command "nn::fgm::sf::IRequest" 3 "Cancel"
  rc-ok)

(defipc-command "nn::fgm::sf::ISession" 0 "Initialize"
  rc-ok)
