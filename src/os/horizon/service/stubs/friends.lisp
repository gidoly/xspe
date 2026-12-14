;;;; friends.lisp - the IPC declarations of friends's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :os.horizon.service)

(defipc-command "nn::friends::detail::ipc::IDaemonSuspendSessionService" 0 "GetReceivableNeighborInfoCountMax"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::friends::detail::ipc::IDaemonSuspendSessionService" 10 "IsNeighborDetectionEnabled"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::friends::detail::ipc::IFriendService" 20302 "GetSnsAccountLinkage"
  :unserved t :nosig t :firmware "5.0.0-19.0.1")

(defipc-command "nn::friends::detail::ipc::IFriendService" 20303 "GetSnsAccountProfile"
  :unserved t :nosig t :firmware "5.0.0-19.0.1")

(defipc-command "nn::friends::detail::ipc::IFriendService" 20304 "GetSnsAccountFriendList"
  :unserved t :nosig t :firmware "5.0.0-19.0.1")

(defipc-command "nn::friends::detail::ipc::IFriendService" 30300 "GetSnsAccountLinkPageUrl"
  :unserved t :nosig t :firmware "5.0.0-19.0.1")

(defipc-command "nn::friends::detail::ipc::IFriendService" 30301 "UnlinkSnsAccount"
  :unserved t :nosig t :firmware "5.0.0-19.0.1")
