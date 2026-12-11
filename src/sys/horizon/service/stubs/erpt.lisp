;;;; erpt.lisp - the IPC declarations of erpt's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::erpt::sf::IAttachment" :fallback "stub_ok")
(defipc-interface "nn::erpt::sf::IContext" :fallback "stub_ok")
(defipc-interface "nn::erpt::sf::IManager" :fallback "stub_ok")
(defipc-interface "nn::erpt::sf::IReport" :fallback "stub_ok")
(defipc-interface "nn::erpt::sf::ISession" :services ("erpt:r") :fallback "stub_ok")

(defipc-command "nn::erpt::sf::IContext" 0 "SubmitContext"
  :buffers ((buf0 #x5) (buf1 #x5))
  :unserved t :firmware "0.0.0+" :layout "ns1/22.5.0")

(defipc-command "nn::erpt::sf::IContext" 1 "CreateReportV0"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5) (buf1 #x5) (buf2 #x5))
  :unserved t :firmware "0.0.0+" :layout "ns1/22.5.0")

(defipc-command "nn::erpt::sf::IContext" 2 "SetInitialLaunchSettingsCompletionTime"
  :args ((in-raw (bytes #x20 8)))
  :unserved t :firmware "3.0.0+" :layout "ns1/22.5.0")

(defipc-command "nn::erpt::sf::IContext" 3 "ClearInitialLaunchSettingsCompletionTime"
  :unserved t :firmware "3.0.0+" :layout "ns1/22.5.0")

(defipc-command "nn::erpt::sf::IContext" 4 "UpdatePowerOnTime"
  :unserved t :nosig t :firmware "3.0.0-11.0.1")

(defipc-command "nn::erpt::sf::IContext" 5 "CreateReportWithAdditionalContext"
  :args ((in-raw (bytes #xC 4)))
  :buffers ((buf0 #x5) (buf1 #x5) (buf2 #x5) (buf3 #x5) (buf4 #x5) (buf5 #x5))
  :unserved t :firmware "UpdateAwakeTime 3.0.0-11.0.1; CreateReportWithAdditionalContext 21.0.0+" :layout "ns1/22.5.0")

(defipc-command "nn::erpt::sf::IContext" 6 "SubmitMultipleContext"
  :buffers ((buf0 #x5) (buf1 #x5) (buf2 #x5))
  :unserved t :firmware "SubmitMultipleCategoryContext 5.0.0-20.5.0; SubmitMultipleContext 21.0.0+" :layout "ns1/22.5.0")

(defipc-command "nn::erpt::sf::IContext" 7 "RegisterRunningApplicationInfo"
  :args ((in-raw (bytes #x10 8)))
  :unserved t :firmware "UpdateApplicationLaunchTime 6.0.0-20.5.0; RegisterRunningApplicationInfo 21.0.0+" :layout "ns1/22.5.0")

(defipc-command "nn::erpt::sf::IContext" 8 "UnregisterRunningApplicationInfo"
  :unserved t :firmware "ClearApplicationLaunchTime 6.0.0-20.5.0; UnregisterRunningApplicationInfo 21.0.0+" :layout "ns1/22.5.0")

(defipc-command "nn::erpt::sf::IContext" 9 "SubmitAttachment"
  :buffers ((buf0 #x5) (buf1 #x5))
  :outs ((out-raw (bytes #x14 4)))
  :unserved t :firmware "8.0.0+" :layout "ns1/22.5.0")

(defipc-command "nn::erpt::sf::IContext" 11 "CreateReportV1"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x5) (buf2 #x5))
  :unserved t :firmware "CreateReport 11.0.0-16.1.0; CreateReportV1 17.0.0+" :layout "ns1/22.5.0")

(defipc-command "nn::erpt::sf::IContext" 12 "CreateReport"
  :args ((in-raw (bytes #xC 4)))
  :buffers ((buf0 #x5) (buf1 #x5) (buf2 #x5))
  :unserved t :firmware "17.0.0+" :layout "ns1/22.5.0")

(defipc-command "nn::erpt::sf::IManager" 0 "GetReportList"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::erpt::sf::IManager" 1 "GetEvent"
  :out-handles ((out-handle0 copy))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::erpt::sf::IManager" 5 "GetAttachmentList"
  :unserved t :nosig t :firmware "8.0.0-19.0.1")

(defipc-command "nn::erpt::sf::ISession" 0 "OpenReport"
  :out-objects ((out-obj0 "nn::erpt::sf::IReport"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::erpt::sf::ISession" 1 "OpenManager"
  :out-objects ((out-obj0 "nn::erpt::sf::IManager"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::erpt::sf::ISession" 2 "OpenAttachment"
  :out-objects ((out-obj0 "nn::erpt::sf::IAttachment"))
  :unserved t :firmware "8.0.0+" :layout "ns1/23.0.1")
