;;;; anif.lisp - Horizon anif IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for anif promoted from service/stubs.

(in-package :os.horizon.service)

(declaim
  (type (unsigned-byte 16) *sh-anif-mru* *sh-anif-mtu*)
  (type (unsigned-byte 32) *anif-drv-state-ev* *anif-drv-list-ev* *anif-drv-ioctl-ev*
        *anif-netif-state-ev* *anif-netif-ioctl-ev* *anif-usr-state-ev*)
)

(defparameter *sh-anif-mru* 1500)
(defparameter *sh-anif-mtu* 1500)
(defparameter *anif-drv-state-ev* event-max)
(defparameter *anif-drv-list-ev* event-max)
(defparameter *anif-drv-ioctl-ev* event-max)
(defparameter *anif-netif-state-ev* event-max)
(defparameter *anif-netif-ioctl-ev* event-max)
(defparameter *anif-usr-state-ev* event-max)

(defun anif-reset ()
  "reset anif batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *sh-anif-mru* 1500 *sh-anif-mtu* 1500
        *anif-drv-state-ev* event-max *anif-drv-list-ev* event-max *anif-drv-ioctl-ev* event-max
        *anif-netif-state-ev* event-max *anif-netif-ioctl-ev* event-max *anif-usr-state-ev* event-max)
  nil)

(defipc-interface "nn::anif::detail::ISfAssignedNetworkInterfaceService" :prefix "anif-asgn" :fallback "stub_ok")
(defipc-interface "nn::anif::detail::ISfDriverService" :prefix "anif-drv" :fallback "stub_ok")
(defipc-interface "nn::anif::detail::ISfDriverServiceCreator" :prefix "anif-drvc" :services ("eth:nd" "wlan:nd") :fallback "stub_ok")
(defipc-interface "nn::anif::detail::ISfNetworkInterfaceService" :prefix "anif-netif" :fallback "stub_ok")
(defipc-interface "nn::anif::detail::ISfUserService" :prefix "anif-usr" :fallback "stub_ok")
(defipc-interface "nn::anif::detail::ISfUserServiceCreator" :prefix "anif-usrc" :services ("bsd:nu") :fallback "stub_ok")

(defipc-command "nn::anif::detail::ISfAssignedNetworkInterfaceService" 0 "AddSession"
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::anif::detail::ISfDriverService" 0 "OpenNetworkInterface"
  :buffers ((buf0 #x21))
  :out-objects ((out-obj0 "nn::anif::detail::ISfNetworkInterfaceService"))
  (sysmisc-give out-obj0 "nn::anif::detail::ISfNetworkInterfaceService"))

(defipc-command "nn::anif::detail::ISfDriverService" 128 "GetDriverInfo"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::anif::detail::ISfDriverService" 129 "GetNetworkInterfaceList"
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::anif::detail::ISfDriverService" 130 "GetStateChangedEvent"
  :out-handles ((out-handle0 copy))
  (when (= *anif-drv-state-ev* event-max) (setq *anif-drv-state-ev* (event-new 0)))
  (if (= *anif-drv-state-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *anif-drv-state-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::anif::detail::ISfDriverService" 131 "GetNetworkInterfaceListUpdatedEvent"
  :out-handles ((out-handle0 copy))
  (when (= *anif-drv-list-ev* event-max) (setq *anif-drv-list-ev* (event-new 0)))
  (if (= *anif-drv-list-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *anif-drv-list-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::anif::detail::ISfDriverService" 384 "Ioctl"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::anif::detail::ISfDriverService" 385 "IoctlRead"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::anif::detail::ISfDriverService" 386 "IoctlWrite"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::anif::detail::ISfDriverService" 387 "IoctlReadWrite"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x21) (buf1 #x22))
  (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::anif::detail::ISfDriverService" 388 "IoctlSetHandle"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::anif::detail::ISfDriverService" 389 "IoctlGetHandle"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  (when (= *anif-drv-ioctl-ev* event-max) (setq *anif-drv-ioctl-ev* (event-new 0)))
  (if (= *anif-drv-ioctl-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *anif-drv-ioctl-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::anif::detail::ISfDriverServiceCreator" 0 "CreateDriverService"
  :out-objects ((out-obj0 "nn::anif::detail::ISfDriverService"))
  (sysmisc-give out-obj0 "nn::anif::detail::ISfDriverService"))

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 0 "Duplicate"
  :args ((in-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::anif::detail::ISfNetworkInterfaceService"))
  (sysmisc-give out-obj0 "nn::anif::detail::ISfNetworkInterfaceService"))

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 1 "BringUp"
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 2 "BringDown"
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 3 "StartCommunication"
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 4 "StopCommunication"
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 5 "CreateSharedMemory"
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 6 "DestroySharedMemory"
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 128 "GetNetworkInterfaceInfo"
  :outs ((out-raw (bytes #xB0 8)))
  (sysh-zero-out out-raw 176) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 129 "GetStateChangedEvent"
  :out-handles ((out-handle0 copy))
  (when (= *anif-netif-state-ev* event-max) (setq *anif-netif-state-ev* (event-new 0)))
  (if (= *anif-netif-state-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *anif-netif-state-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 130 "GetRxQueue"
  :outs ((out-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy) (out-handle1 copy) (out-handle2 copy))
  (sysh-zero-out out-raw 4) (sysh-events out-handle0 out-handle1 out-handle2))

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 131 "GetTxQueue"
  :outs ((out-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy) (out-handle1 copy) (out-handle2 copy))
  (sysh-zero-out out-raw 4) (sysh-events out-handle0 out-handle1 out-handle2))

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 256 "SetMacAddress"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 257 "SetMru"
  :args ((in-raw (bytes #x2 2)))
  (setq *sh-anif-mru* (wr16 in-raw)) rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 258 "SetMtu"
  :args ((in-raw (bytes #x2 2)))
  (setq *sh-anif-mtu* (wr16 in-raw)) rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 259 "SetFeatures"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 260 "SetMulticastFilter"
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 261 "SetRxBufferSize"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 262 "SetTxBufferSize"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 384 "Ioctl"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 385 "IoctlRead"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 386 "IoctlWrite"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 387 "IoctlReadWrite"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x21) (buf1 #x22))
  (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 388 "IoctlSetHandle"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 389 "IoctlGetHandle"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  (when (= *anif-netif-ioctl-ev* event-max) (setq *anif-netif-ioctl-ev* (event-new 0)))
  (if (= *anif-netif-ioctl-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *anif-netif-ioctl-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::anif::detail::ISfUserService" 0 "Assign"
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::anif::detail::ISfAssignedNetworkInterfaceService"))
  (sysmisc-give out-obj0 "nn::anif::detail::ISfAssignedNetworkInterfaceService"))

(defipc-command "nn::anif::detail::ISfUserService" 128 "GetUserInfo"
  :outs ((out-raw (bytes #x9 1)))
  (sysh-zero-out out-raw 9) rc-ok)

;; UNVERIFIED: persistent event shared across repeated calls
(defipc-command "nn::anif::detail::ISfUserService" 129 "GetStateChangedEvent"
  :out-handles ((out-handle0 copy))
  (when (= *anif-usr-state-ev* event-max) (setq *anif-usr-state-ev* (event-new 0)))
  (if (= *anif-usr-state-ev* event-max)
      rc-out-of-handles
      (let ((h (event-new-handle *anif-usr-state-ev*)))
        (declare (type (unsigned-byte 32) h))
        (if (= h 0) rc-out-of-handles (progn (setq out-handle0 h) rc-ok)))))

(defipc-command "nn::anif::detail::ISfUserServiceCreator" 0 "CreateUserService"
  :out-objects ((out-obj0 "nn::anif::detail::ISfUserService"))
  (sysmisc-give out-obj0 "nn::anif::detail::ISfUserService"))
