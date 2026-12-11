;;;; friends.lisp - Horizon friends IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for friends promoted from service/stubs.

(in-package :sys.horizon.service)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10110 "GetFriendProfileImage"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10111 "GetFriendProfileImageWithImageSize"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10200 "SendFriendRequestForApplication"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  :buffers ((buf0 #x19 u8 769) (buf1 #x19 u8 769))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10211 "AddFacedFriendRequestForApplication"
  :args ((pid pid) (in-raw (bytes #x78 8)))
  :buffers ((buf0 #x19 u8 769) (buf1 #x19 u8 769) (buf2 #x5))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10500 "GetProfileList"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10501 "GetProfileListV2"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10610 "UpdateUserPresence"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 10702 "AddPlayHistory"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 769) (buf1 #x19 u8 769) (buf2 #x19 u8 769))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 11000 "GetProfileImageUrl"
  :args ((in-raw (bytes #xa4 4)))
  :outs ((out-raw (bytes #xa0 8)))
  (sysh-zero-out out-raw 160) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 11001 "GetProfileImageUrlV2"
  :args ((in-raw (bytes #xa4 4)))
  :outs ((out-raw (bytes #xa0 8)))
  (sysh-zero-out out-raw 160) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20100 "GetFriendCount"
  :args ((pid pid) (in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20101 "GetNewlyFriendCount"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20102 "GetFriendDetailedInfo"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20103 "SyncFriendList"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20104 "RequestSyncFriendList"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20105 "GetFriendListForViewer"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20106 "UpdateFriendInfoForViewer"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20107 "GetFriendDetailedInfoV2"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20108 "GetFriendListForViewerV2"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20109 "UpdateFriendInfoForViewerV2"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20110 "LoadFriendSetting"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20111 "LoadFriendSettingV2"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20200 "GetReceivedFriendRequestCount"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20201 "GetFriendRequestListV1"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20202 "GetFriendRequestListV2"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20203 "GetFriendRequestReceivedNotificationCount"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20300 "GetFriendCandidateList"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20301 "GetNintendoNetworkIdInfo"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x1a) (buf1 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20400 "GetBlockedUserListV1"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20401 "SyncBlockedUserList"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20402 "GetBlockedUserListV2"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20500 "GetProfileExtraListV1"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20501 "GetRelationship"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20502 "GetProfileExtraListV2"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20600 "GetUserPresenceViewV1"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20601 "GetUserPresenceViewV2"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20700 "GetPlayHistoryListV1"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20701 "GetPlayHistoryStatistics"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20702 "GetPlayHistoryListV2"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20800 "LoadUserSettingV1"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20801 "SyncUserSetting"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20802 "LoadUserSettingV2"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 20900 "RequestListSummaryOverlayNotification"
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 21000 "GetExternalApplicationCatalog"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 22000 "GetReceivedFriendInvitationListV1"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 22001 "GetReceivedFriendInvitationDetailedInfoV1"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 22002 "GetReceivedFriendInvitationListV2"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 22003 "GetReceivedFriendInvitationDetailedInfoV2"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 22010 "GetReceivedFriendInvitationCountCache"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30100 "DropFriendNewlyFlags"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30101 "DeleteFriend"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30110 "DropFriendNewlyFlag"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30120 "ChangeFriendFavoriteFlag"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30121 "ChangeFriendOnlineNotificationFlag"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30130 "SetFriendNote"
  :args ((in-raw (bytes #x70 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30131 "RequestUploadPendingNote"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30190 "RequestSyncLocalUpdates"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30200 "SendFriendRequest"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30201 "SendFriendRequestWithApplicationInfoV1"
  :args ((in-raw (bytes #x30 8)))
  :buffers ((buf0 #x19 u8 769) (buf1 #x19 u8 769))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30202 "CancelFriendRequest"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30203 "AcceptFriendRequest"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30204 "RejectFriendRequest"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30205 "ReadFriendRequest"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30210 "GetFacedFriendRequestRegistrationKey"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x40 8)))
  (sysh-zero-out out-raw 64) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30211 "AddFacedFriendRequest"
  :args ((in-raw (bytes #x78 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30212 "CancelFacedFriendRequest"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30213 "GetFacedFriendRequestProfileImage"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30214 "GetFacedFriendRequestProfileImageFromPath"
  :buffers ((buf0 #x9) (buf1 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30215 "SendFriendRequestWithExternalApplicationCatalogId"
  :args ((in-raw (bytes #x30 8)))
  :buffers ((buf0 #x19 u8 769) (buf1 #x19 u8 769))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30216 "ResendFacedFriendRequest"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30217 "SendFriendRequestWithNintendoNetworkIdInfo"
  :args ((in-raw (bytes #x80 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30218 "SendFriendRequestWithApplicationInfoV2"
  :args ((in-raw (bytes #x38 8)))
  :buffers ((buf0 #x19 u8 769) (buf1 #x19 u8 769))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30400 "BlockUser"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30401 "BlockUserWithApplicationInfoV1"
  :args ((in-raw (bytes #x30 8)))
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30402 "UnblockUser"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30403 "BlockUserWithApplicationInfoV2"
  :args ((in-raw (bytes #x38 8)))
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30500 "GetProfileExtraFromFriendCodeV1"
  :args ((in-raw (bytes #x30 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30501 "GetProfileExtraFromFriendCodeV2"
  :args ((in-raw (bytes #x30 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30700 "DeletePlayHistory"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30701 "AddPlayHistoryWithApplication"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x19 u8 769) (buf1 #x19 u8 769) (buf2 #x19 u8 769))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30810 "ChangePresencePermission"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30811 "ChangeFriendRequestReception"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30812 "ChangePlayLogPermission"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30820 "IssueFriendCode"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30830 "ClearPlayLog"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30900 "SendFriendInvitationV1"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x15) (buf1 #x9) (buf2 #x5))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30901 "SendFriendInvitationV2"
  :args ((in-raw (bytes #x30 8)))
  :buffers ((buf0 #x15) (buf1 #x9) (buf2 #x5))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30910 "ReadFriendInvitation"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 30911 "ReadAllFriendInvitations"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 31000 "OpenUser"
  :args ((in-raw (bytes #x28 8)))
  :out-objects ((out-obj0 "nn::friends::detail::ipc::INotificationService"))
  (sysmisc-give out-obj0 "nn::friends::detail::ipc::INotificationService"))

(defipc-command "nn::friends::detail::ipc::IFriendService" 40100 "DeleteFriendListCache"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 40400 "DeleteBlockedUserListCache"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::IFriendService" 49900 "DeleteNetworkServiceAccountCache"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::friends::detail::ipc::INotificationService" 1 "Clear"
  rc-ok)
