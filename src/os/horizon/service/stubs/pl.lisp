;;;; pl.lisp - the IPC declarations of pl's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :os.horizon.service)

(defipc-interface "nn::pl::detail::IPlatformServiceManagerForSystem" :fallback "stub_ok")
(defipc-interface "nn::pl::sharedresource::detail::IFontService" :fallback "stub_ok") ; ounceOnly
(defipc-interface "nn::pl::sharedresource::detail::IPlatformSharedResourceManager" :fallback "stub_ok")

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 1000 "LoadNgWordDataForPlatformRegionChina"
  :unserved t :nosig t :firmware "9.0.0-20.5.0")

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 1001 "GetNgWordDataSizeForPlatformRegionChina"
  :unserved t :nosig t :firmware "9.0.0-20.5.0")

(defipc-command "nn::pl::sharedresource::detail::IFontService" 0 "Cmd0"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::pl::sharedresource::detail::IFontService" 1 "Cmd1"
  :unserved t :nosig t :firmware "0.0.0+")
