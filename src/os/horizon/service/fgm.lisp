;;;; fgm.lisp - Horizon fgm IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Stateful HLE init/cancel tracking for fgm promoted from service/stubs.

(in-package :os.horizon.service)

(defun fgm-reset ()
  "reset fgm HLE state at boot (services-reset, hooks.lisp)"
  nil)

(defipc-command "nn::fgm::sf::IDebugger" 0 "Initialize_3"
  (setf (aref *obj-data* self) 1)
  rc-ok)

(defipc-command "nn::fgm::sf::IDebugger" 1 "Read"
  rc-ok)

(defipc-command "nn::fgm::sf::IDebugger" 2 "Cancel_2"
  (setf (aref *obj-data* self) 0)
  rc-ok)

(defipc-command "nn::fgm::sf::IRequest" 0 "Initialize_2"
  (setf (aref *obj-data* self) 1)
  rc-ok)

(defipc-command "nn::fgm::sf::IRequest" 1 "Set"
  rc-ok)

(defipc-command "nn::fgm::sf::IRequest" 2 "Get"
  rc-ok)

(defipc-command "nn::fgm::sf::IRequest" 3 "Cancel"
  (setf (aref *obj-data* self) 0)
  rc-ok)

(defipc-command "nn::fgm::sf::ISession" 0 "Initialize"
  (setf (aref *obj-data* self) 1)
  rc-ok)
