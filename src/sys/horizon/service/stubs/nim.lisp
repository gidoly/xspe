;;;; nim.lisp - the IPC declarations of nim's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::nim::detail::IAsyncData" :fallback "stub_ok")
(defipc-interface "nn::nim::detail::IAsyncProgressResult" :fallback "stub_ok")
(defipc-interface "nn::nim::detail::IAsyncResult" :fallback "stub_ok")
(defipc-interface "nn::nim::detail::IAsyncValue" :fallback "stub_ok")
(defipc-interface "nn::nim::detail::INetworkInstallManager" :fallback "stub_ok")
(defipc-interface "nn::nim::detail::IShopServiceAccessSystemInterface" :services ("nim:ecas") :fallback "stub_ok")
(defipc-interface "nn::nim::detail::IShopServiceAsync" :fallback "stub_ok")
(defipc-interface "nn::nim::detail::IShopServiceManager" :services ("nim:shp") :fallback "stub_ok")

(defipc-command "nn::nim::detail::INetworkInstallManager" 47 "FindMaxRequiredApplicationVersionOfTask"
  :unserved t :nosig t :firmware "4.0.0-9.2.0")

(defipc-command "nn::nim::detail::INetworkInstallManager" 91 "Cmd91"
  :unserved t :nosig t :firmware "6.0.0-14.1.2")

(defipc-command "nn::nim::detail::IShopServiceAccessor" 0 "CreateAsyncInterface"
  :args ((in-raw (bytes #x20 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IShopServiceAsync"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::nim::detail::IShopServiceManager" 102 "RequestDeviceAccountStatus"
  :unserved t :nosig t :firmware "1.0.0-14.1.2")

(defipc-command "nn::nim::detail::IShopServiceManager" 103 "GetDeviceAccountInfo"
  :unserved t :nosig t :firmware "1.0.0-14.1.2")

(defipc-command "nn::nim::detail::IShopServiceManager" 104 "RequestDeviceRegistrationInfo"
  :unserved t :nosig t :firmware "1.0.0-14.1.2")

(defipc-command "nn::nim::detail::IShopServiceManager" 105 "RequestTransferDeviceAccount"
  :unserved t :nosig t :firmware "1.0.0-14.1.2")

(defipc-command "nn::nim::detail::IShopServiceManager" 106 "RequestSyncRegistration"
  :unserved t :nosig t :firmware "3.0.0-14.1.2")

(defipc-command "nn::nim::detail::IShopServiceManager" 303 "HasDeviceLink"
  :unserved t :nosig t :firmware "1.0.0-13.2.1")

(defipc-command "nn::nim::detail::IShopServiceManager" 305 "RequestCreateVirtualAccount"
  :unserved t :nosig t :firmware "4.0.0-13.2.1")

(defipc-command "nn::nim::detail::IShopServiceManager" 400 "GetAccountByVirtualAccount"
  :unserved t :nosig t :firmware "1.0.0-13.2.1")

(defipc-command "nn::nim::detail::IShopServiceManager" 401 "GetVirtualAccount"
  :unserved t :nosig t :firmware "6.0.0-13.2.1")

(defipc-command "nn::nim::detail::IShopServiceManager" 501 "RequestDownloadTicket"
  :unserved t :nosig t :firmware "1.0.0-14.1.2")
