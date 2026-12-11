;;;; eth.lisp - Horizon eth IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for eth promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::eth::sf::IEthInterface" 0 "Initialize"
  rc-ok)

(defipc-command "nn::eth::sf::IEthInterface" 1 "Cancel"
  rc-ok)

(defipc-command "nn::eth::sf::IEthInterface" 2 "GetResult"
  rc-ok)

(defipc-command "nn::eth::sf::IEthInterface" 3 "GetMediaList"
  rc-ok)

(defipc-command "nn::eth::sf::IEthInterface" 4 "SetMediaType"
  rc-ok)

(defipc-command "nn::eth::sf::IEthInterface" 5 "GetMediaType"
  rc-ok)

(defipc-command "nn::eth::sf::IEthInterface" 6 "GetMacAddress"
  rc-ok)

(defipc-command "nn::eth::sf::IEthInterfaceGroup" 0 "GetReadableHandle"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::eth::sf::IEthInterfaceGroup" 1 "Cancel"
  rc-ok)

(defipc-command "nn::eth::sf::IEthInterfaceGroup" 2 "GetResult"
  rc-ok)

(defipc-command "nn::eth::sf::IEthInterfaceGroup" 3 "GetInterfaceList"
  rc-ok)

(defipc-command "nn::eth::sf::IEthInterfaceGroup" 4 "GetInterfaceCount"
  rc-ok)
