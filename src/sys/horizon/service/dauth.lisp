;;;; dauth.lisp - Horizon dauth IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for dauth promoted from service/stubs.

(in-package :sys.horizon.service)

(declaim
  (type (unsigned-byte 32) *dauth-elic-unused*)
)

(defparameter *dauth-elic-unused* 0)

(defun dauth-reset ()
  "reset dauth batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *dauth-elic-unused* 0)
  nil)

(defipc-command "nn::dauth::detail::IAsyncResult" 0 "GetResult"
  rc-ok)

(defipc-command "nn::dauth::detail::IAsyncResult" 1 "Cancel"
  rc-ok)

(defipc-command "nn::dauth::detail::IAsyncResult" 2 "IsAvailable"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::dauth::detail::IAsyncResult" 3 "GetSystemEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::dauth::detail::IService" 0 "EnsureAuthenticationTokenCacheAsync"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::dauth::detail::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::dauth::detail::IAsyncResult"))

(defipc-command "nn::dauth::detail::IService" 1 "LoadAuthenticationTokenCache"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 8 0) rc-ok)

(defipc-command "nn::dauth::detail::IService" 2 "InvalidateAuthenticationTokenCache"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::dauth::detail::IService" 3 "IsDeviceAuthenticationTokenCacheAvailable"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 8 0) (out-put (+ out-raw 8) 8 0) rc-ok)

(defipc-command "nn::dauth::detail::IService" 10 "EnsureEdgeTokenCacheAsync"
  :args ((in-raw (bytes #x18 8)))
  :out-objects ((out-obj0 "nn::dauth::detail::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::dauth::detail::IAsyncResult"))

(defipc-command "nn::dauth::detail::IService" 11 "LoadEdgeTokenCache"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 8 0) rc-ok)

(defipc-command "nn::dauth::detail::IService" 12 "InvalidateEdgeTokenCache"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::dauth::detail::IService" 13 "IsEdgeTokenCacheAvailable"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 8 0) (out-put (+ out-raw 8) 8 0) rc-ok)

(defipc-command "nn::dauth::detail::IService" 20 "EnsureApplicationAuthenticationCacheAsync"
  :args ((in-raw (bytes #x20 8)))
  :out-objects ((out-obj0 "nn::dauth::detail::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::dauth::detail::IAsyncResult"))

(defipc-command "nn::dauth::detail::IService" 21 "LoadApplicationAuthenticationTokenCache"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 8 0) rc-ok)

(defipc-command "nn::dauth::detail::IService" 23 "IsApplicationAuthenticationCacheAvailable"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0) rc-ok)

(defipc-command "nn::dauth::detail::IService" 24 "InvalidateApplicationAuthenticationCache"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::dauth::detail::IService" 1000 "GetInactiveElicenseUsedEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::dauth::detail::IService" 22 "LoadApplicationNetworkServiceClientConfigCache"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x1A))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size)
  (sysg-zero-out out-raw 8)
  rc-ok)

(defipc-command "nn::dauth::detail::IService" 9000 "ImportVirtualClientCertificate"
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::dauth::detail::IService" 9010 "DeleteVirtualClientCertificate"
  rc-ok)
