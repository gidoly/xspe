;;;; nsd.lisp - the IPC declarations of nsd's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-command "nn::nsd::detail::IManager" 5 "GetSettingUrl"
  :buffers ((buf0 #x16))
  :unserved t :firmware "11.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::nsd::detail::IManager" 10 "GetSettingName"
  :buffers ((buf0 #x16))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::nsd::detail::IManager" 12 "GetDeviceId"
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::nsd::detail::IManager" 13 "DeleteSettings"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::nsd::detail::IManager" 14 "ImportSettings"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5) (buf1 #x6))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::nsd::detail::IManager" 15 "SetChangeEnvironmentIdentifierDisabled"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::nsd::detail::IManager" 30 "GetNasServiceSetting"
  :buffers ((buf0 #x16) (buf1 #x15))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::nsd::detail::IManager" 31 "GetNasServiceSettingEx"
  :buffers ((buf0 #x16) (buf1 #x15))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::nsd::detail::IManager" 40 "GetNasRequestFqdn"
  :buffers ((buf0 #x16))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::nsd::detail::IManager" 41 "GetNasRequestFqdnEx"
  :buffers ((buf0 #x16))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::nsd::detail::IManager" 42 "GetNasApiFqdn"
  :buffers ((buf0 #x16))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::nsd::detail::IManager" 43 "GetNasApiFqdnEx"
  :buffers ((buf0 #x16))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::nsd::detail::IManager" 50 "GetCurrentSetting"
  :buffers ((buf0 #x6))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::nsd::detail::IManager" 51 "WriteTestParameter"
  :buffers ((buf0 #x5))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::nsd::detail::IManager" 52 "ReadTestParameter"
  :buffers ((buf0 #x6))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::nsd::detail::IManager" 60 "ReadSaveDataFromFsForTest"
  :buffers ((buf0 #x6))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::nsd::detail::IManager" 61 "WriteSaveDataToFsForTest"
  :buffers ((buf0 #x5))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::nsd::detail::IManager" 62 "DeleteSaveDataOfFsForTest"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::nsd::detail::IManager" 63 "IsChangeEnvironmentIdentifierDisabled"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::nsd::detail::IManager" 64 "SetWithoutDomainExchangeFqdns"
  :buffers ((buf0 #x5))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::nsd::detail::IManager" 101 "SetApplicationServerEnvironmentType"
  :args ((in-raw (bytes #x1 1)))
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::nsd::detail::IManager" 102 "DeleteApplicationServerEnvironmentType"
  :unserved t :firmware "10.0.0+" :layout "ns1/23.0.1")
