;;;; spl.lisp - the IPC declarations of spl's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::spl::detail::ICryptoInterface" :fallback "stub_ok")
(defipc-interface "nn::spl::detail::IEsInterface" :services ("spl:es") :fallback "stub_ok")
(defipc-interface "nn::spl::detail::IFsInterface" :services ("spl:fs") :fallback "stub_ok")
(defipc-interface "nn::spl::detail::ILdnInterface" :services ("spl:ldn") :fallback "stub_ok") ; ounceOnly
(defipc-interface "nn::spl::detail::IManuInterface" :services ("spl:manu") :fallback "stub_ok")
(defipc-interface "nn::spl::detail::ISslInterface" :services ("spl:ssl") :fallback "stub_ok")

(defipc-command "nn::spl::detail::ILdnInterface" 0 "GenerateRandomBytes"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::spl::detail::ILdnInterface" 1 "GetConfig"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::spl::detail::ILdnInterface" 2 "Cmd2"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::spl::detail::ILdnInterface" 3 "Cmd3"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::spl::detail::ILdnInterface" 4 "Cmd4"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::spl::detail::ILdnInterface" 5 "GetConfigWithBuffer"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::spl::detail::ILdnInterface" 7000 "GenerateNxAdvertiseKey"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::spl::detail::ILdnInterface" 7001 "GenerateNxSessionKey"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::spl::detail::ILdnInterface" 7002 "GenerateNxLp2pKeyIndex1"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::spl::detail::ILdnInterface" 7003 "GenerateNxLp2pKeyIndex2"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::spl::detail::ILdnInterface" 7004 "GenerateOunceAdvertiseKey"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::spl::detail::ILdnInterface" 7005 "GenerateOunceSessionKey"
  :unserved t :nosig t :firmware "0.0.0+")
