;;;; eth.lisp - Horizon eth IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Persistent readable event and offline state tracking for eth.

(in-package :os.horizon.service)

(declaim (type (unsigned-byte 32) *eth-ev*))
(defparameter *eth-ev* event-max)

(defun eth-reset ()
  "reset eth HLE persistent event at boot (services-reset, hooks.lisp)"
  (setq *eth-ev* event-max)
  nil)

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
  (when (= *eth-ev* event-max) (setq *eth-ev* (event-new 0)))
  (if (= *eth-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *eth-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::eth::sf::IEthInterfaceGroup" 1 "Cancel"
  rc-ok)

(defipc-command "nn::eth::sf::IEthInterfaceGroup" 2 "GetResult"
  rc-ok)

(defipc-command "nn::eth::sf::IEthInterfaceGroup" 3 "GetInterfaceList"
  rc-ok)

(defipc-command "nn::eth::sf::IEthInterfaceGroup" 4 "GetInterfaceCount"
  rc-ok)
