;;;; pctl.lisp - Horizon pctl IPC service commands and HLE state.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: Offline/default HLE state and IPC handlers for pctl promoted from service/stubs.

(in-package :sys.horizon.service)

(declaim
  (type (unsigned-byte 32) *si-kv-18*)
  (type (unsigned-byte 8) *si-kv-19*)
)

(defparameter *si-kv-18* 0)
(defparameter *si-kv-19* 0)

(defun pctl-reset ()
  "reset pctl batch HLE state at boot (services-reset, hooks.lisp)"
  (setq *si-kv-18* 0 *si-kv-19* 0)
  nil)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1005 "ConfirmSystemSettingsPermission"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1007 "RevertRestrictionTemporaryUnlocked"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1008 "EnterRestrictedSystemSettings"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1009 "LeaveRestrictedSystemSettings"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1011 "RevertRestrictedSystemSettingsEntered"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1020 "ConfirmLaunchSharedApplicationPermission"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1021 "TryBeginFreeCommunicationForStreamPlay"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1022 "EndFreeCommunicationForStreamPlay"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1034 "GetSafetyLevelSettings"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x3 1)))
  (sysh-zero-out out-raw 3) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1036 "SetCustomSafetyLevelSettings"
  :args ((in-raw (bytes #x3 1)))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1037 "GetDefaultRatingOrganization"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-18*) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1038 "SetDefaultRatingOrganization"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-18* (wr32 in-raw)) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1042 "AddToFreeCommunicationApplicationList"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1043 "DeleteSettings"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1044 "GetFreeCommunicationApplicationList"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1045 "UpdateFreeCommunicationApplicationList"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1046 "DisableFeaturesForReset"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1047 "NotifyApplicationDownloadStartedOld"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1048 "NotifyNetworkProfileCreated"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1049 "ResetFreeCommunicationApplicationList"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1050 "AddToFreeCommunicationApplicationList_1050"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1051 "NotifyApplicationDownloadStarted"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1061 "ConfirmStereoVisionRestrictionConfigurable"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1062 "GetStereoVisionRestriction"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-19*) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1063 "SetStereoVisionRestriction"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-19* (wr8 in-raw)) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1064 "ResetConfirmedStereoVisionPermission"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1201 "UnlockRestrictionTemporarily"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1202 "UnlockSystemSettingsRestriction"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1203 "SetPinCode"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1204 "GenerateInquiryCode"
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1205 "CheckMasterKey"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1206 "GetPinCodeLength"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1207 "GetPinCodeChangedEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1208 "GetPinCode"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1406 "GetSettingsLastUpdated"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1411 "GetPairingAccountInfo"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1421 "GetAccountNickname"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1424 "GetAccountState"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1451 "StartPlayTimer"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1452 "StopPlayTimer"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1454 "GetPlayTimerRemainingTime"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1455 "IsRestrictedByPlayTimer"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1458 "IsPlayTimerAlarmDisabled"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1471 "NotifyWrongPinCodeInputManyTimes"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1472 "CancelNetworkRequest"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1474 "ClearUnlinkedEvent"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1475 "GetExtendedPlayTimerEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1501 "SetTimerEventEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1601 "DisableAllFeatures"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1602 "PostEnableAllFeatures"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1603 "IsAllFeaturesDisabled"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1901 "DeleteFromFreeCommunicationApplicationListForDebug"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1902 "ClearFreeCommunicationApplicationListForDebug"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1903 "GetExemptApplicationListCountForDebug"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1904 "GetExemptApplicationListForDebug"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1905 "UpdateExemptApplicationListForDebug"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1906 "AddToExemptApplicationListForDebug"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1907 "DeleteFromExemptApplicationListForDebug"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1908 "ClearExemptApplicationListForDebug"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1941 "DeletePairing"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1952 "GetPlayTimerSpentTimeForTest"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1953 "SetPlayTimerAlarmDisabledForDebug"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1954 "IsBedtimeAlarmEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1955 "GetBedtimeAlarmTime"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1956 "GetBedtimeAlarmTimeHour"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1957 "GetBedtimeAlarmTimeMinute"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1958 "GetBedtimeAlarmResetTimeHour"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1959 "GetBedtimeAlarmResetTimeMinute"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 1960 "GetExtraPlayingTimeForDebug"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2001 "RequestPairingAsync"
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 8) (sysmisc-event out-handle0 1))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2002 "FinishRequestPairing"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2003 "AuthorizePairingAsyncOld"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 8) (sysmisc-event out-handle0 1))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2004 "FinishAuthorizePairing"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2005 "RetrievePairingInfoAsync"
  :outs ((out-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 8) (sysmisc-event out-handle0 1))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2006 "FinishRetrievePairingInfo"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2007 "UnlinkPairingAsync"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 8) (sysmisc-event out-handle0 1))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2008 "FinishUnlinkPairing"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2009 "GetAccountMiiImageAsync"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #xc 4)))
  :out-handles ((out-handle0 copy))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 12) (sysmisc-event out-handle0 1))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2010 "FinishGetAccountMiiImage"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2011 "GetAccountMiiImageContentTypeAsync"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #xc 4)))
  :out-handles ((out-handle0 copy))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 12) (sysmisc-event out-handle0 1))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2012 "FinishGetAccountMiiImageContentType"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2013 "SynchronizeParentalControlSettingsAsync"
  :outs ((out-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 8) (sysmisc-event out-handle0 1))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2014 "FinishSynchronizeParentalControlSettings"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2015 "FinishSynchronizeParentalControlSettingsWithLastUpdated"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2016 "RequestUpdateExemptionListAsync"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 8) (sysmisc-event out-handle0 1))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2017 "AuthorizePairingAsync"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 8) (sysmisc-event out-handle0 1))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2019 "RequestUpdateDeviceUsersBackground"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2021 "RequestCopyPairingAsync"
  :outs ((out-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 8) (sysmisc-event out-handle0 1))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2022 "FinishRequestCopyPairing"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2023 "IsFromPairingActiveDevice"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 2024 "RollbackCopyPairing"
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 3001 "GetErrorContextChangedEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 9401 "GetEvents"
  :args ((in-raw (bytes #x2 2)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 9402 "GetEventsWithJson"
  :buffers ((buf0 #x6) (buf1 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 9403 "RequestPostEvents_9403"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 9404 "GetPostEventInterval_9404"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 9405 "SetPostEventInterval_9405"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 145601 "GetPlayTimerSettings"
  :outs ((out-raw (bytes #x44 4)))
  (sysh-zero-out out-raw 68) rc-ok)

(defipc-command "nn::pctl::detail::ipc::IParentalControlService" 195101 "SetPlayTimerSettingsForDebug"
  :args ((in-raw (bytes #x44 4)))
  rc-ok)
