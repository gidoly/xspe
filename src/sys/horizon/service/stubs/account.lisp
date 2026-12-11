;;;; account.lisp - the IPC declarations of account's interfaces that have no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; Imported once from the user's all_ipc.json ([ALLIPC]) and Switch-Ghidra-Guides' IPC dumps
;;;; ([SWGHIDRA]); edited here from then on (README.md in this folder).

(in-package :sys.horizon.service)

(defipc-interface "nn::account::IAccountEntityServiceForAccountPolicy" :services ("acc:e") :fallback "stub_ok")
(defipc-interface "nn::account::IAccountEntityServiceForApplication" :fallback "stub_ok")
(defipc-interface "nn::account::IAccountServiceForSystemServiceWithProfileEditor" :services ("acc:e:u2") :fallback "stub_ok")
(defipc-interface "nn::account::IBaasAccessTokenAccessor" :services ("acc:aa") :fallback "stub_ok")
(defipc-interface "nn::account::baas::IAsyncContextForLoginForOnlinePlay" :fallback "stub_ok")
(defipc-interface "nn::account::baas::IFloatingRegistrationRequest" :fallback "stub_ok")
(defipc-interface "nn::account::baas::IGuestLoginRequest" :fallback "stub_ok")
(defipc-interface "nn::account::detail::IAsyncNetworkServiceLicenseKindContext" :fallback "stub_ok")
(defipc-interface "nn::account::detail::INotifier" :fallback "stub_ok")
(defipc-interface "nn::account::detail::ISessionObject" :fallback "stub_ok")
(defipc-interface "nn::account::detail::IUserStateManager" :fallback "stub_ok")
(defipc-interface "nn::account::http::IOAuthProcedure" :fallback "stub_ok")
(defipc-interface "nn::account::nas::IAuthorizationRequest" :fallback "stub_ok")
(defipc-interface "nn::account::nas::IOAuthProcedureForExternalNsa" :fallback "stub_ok")
(defipc-interface "nn::account::nas::IOAuthProcedureForNintendoAccountLinkage" :fallback "stub_ok")
(defipc-interface "nn::account::nas::IOAuthProcedureForUserRegistration" :fallback "stub_ok")

(defipc-alias "acc:e:u1" "nn::account::IAccountServiceForSystemService")

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 191 "UpdateNotificationReceiverInfo"
  :unserved t :nosig t :firmware "13.0.0-19.0.1")

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 402 "GetPinCode"
  :unserved t :nosig t :firmware "18.0.0-19.0.1")

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 411 "ResetPinCodeErrorCount"
  :unserved t :nosig t :firmware "18.0.0-19.0.1")

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 412 "IncrementPinCodeErrorCount"
  :unserved t :nosig t :firmware "18.0.0-19.0.1")

(defipc-command "nn::account::IAccountServiceForAdministrator" 150 "AuthenticateApplicationAsync"
  :unserved t :nosig t :firmware "10.0.0-10.2.0")

(defipc-command "nn::account::IAccountServiceForAdministrator" 190 "GetUserLastOpenedApplication"
  :unserved t :nosig t :firmware "1.0.0-9.2.0")

(defipc-command "nn::account::IAccountServiceForAdministrator" 191 "UpdateNotificationReceiverInfo"
  :unserved t :nosig t :firmware "ActivateOpenContextHolder 5.0.0-5.1.0; UpdateNotificationReceiverInfo 7.0.0-19.0.1")

(defipc-command "nn::account::IAccountServiceForAdministrator" 402 "GetPinCode"
  :unserved t :nosig t :firmware "18.0.0-19.0.1")

(defipc-command "nn::account::IAccountServiceForAdministrator" 411 "ResetPinCodeErrorCount"
  :unserved t :nosig t :firmware "18.0.0-19.0.1")

(defipc-command "nn::account::IAccountServiceForAdministrator" 412 "IncrementPinCodeErrorCount"
  :unserved t :nosig t :firmware "18.0.0-19.0.1")

(defipc-command "nn::account::IAccountServiceForSystemService" 150 "AuthenticateApplicationAsync"
  :unserved t :nosig t :firmware "10.0.0-10.2.0")

(defipc-command "nn::account::IAccountServiceForSystemService" 190 "GetUserLastOpenedApplication"
  :unserved t :nosig t :firmware "1.0.0-9.2.0")

(defipc-command "nn::account::IAccountServiceForSystemService" 191 "UpdateNotificationReceiverInfo"
  :unserved t :nosig t :firmware "UpdateNotificationReceiverInfo 0.0.0+; ActivateOpenContextHolder 5.0.0-5.1.0; UpdateNotificationReceiverInfo 7.0.0-19.0.1")

(defipc-command "nn::account::IAccountServiceForSystemService" 402 "GetPinCode"
  :unserved t :nosig t :firmware "18.0.0-19.0.1")

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 191 "UpdateNotificationReceiverInfo"
  :unserved t :nosig t :firmware "13.0.0-19.0.1")

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 402 "GetPinCode"
  :unserved t :nosig t :firmware "18.0.0-19.0.1")

(defipc-command "nn::account::IBaasAccessTokenAccessor" 50 "RegisterNotificationTokenAsync"
  :unserved t :nosig t :firmware "1.0.0-6.2.0")

(defipc-command "nn::account::IBaasAccessTokenAccessor" 51 "UnregisterNotificationTokenAsync"
  :unserved t :nosig t :firmware "1.0.0-6.2.0")

(defipc-command "nn::account::baas::IAdministrator" 0 "CheckAvailability"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 1 "GetAccountId"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 2 "EnsureIdTokenCacheAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 3 "LoadIdTokenCacheDeprecated"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "LoadIdTokenCache 1.0.0-18.1.0; LoadIdTokenCacheDeprecated 19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 4 "LoadIdTokenCache"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 100 "SetSystemProgramIdentification"
  :args ((pid pid))
  :buffers ((buf0 #x19 u8 #x301))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 101 "RefreshNotificationTokenAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  :unserved t :firmware "7.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 110 "GetServiceEntryRequirementCache"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 111 "InvalidateServiceEntryRequirementCache"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "4.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 112 "InvalidateTokenCache"
  :unserved t :nosig t :firmware "4.0.0-6.2.0")

(defipc-command "nn::account::baas::IAdministrator" 113 "GetServiceEntryRequirementCacheForOnlinePlay"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "6.1.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 120 "GetNintendoAccountId"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 121 "CalculateNintendoAccountAuthenticationFingerprint"
  :outs ((out-raw (bytes #x20 8)))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 130 "GetNintendoAccountUserResourceCache"
  :buffers ((buf0 #x1A) (buf1 #x6))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 131 "RefreshNintendoAccountUserResourceCacheAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 132 "RefreshNintendoAccountUserResourceCacheAsyncIfSecondsElapsed"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 133 "GetNintendoAccountVerificationUrlCache"
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 134 "RefreshNintendoAccountVerificationUrlCacheAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 135 "RefreshNintendoAccountVerificationUrlCacheAsyncIfSecondsElapsed"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 136 "GetNintendoAccountUserResourceCache_136"
  :buffers ((buf0 #x1A) (buf1 #x6))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 140 "GetNetworkServiceLicenseCache"
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 142 "RefreshNetworkServiceLicenseCacheAsyncIfSecondsElapsed"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  :unserved t :firmware "5.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 150 "CreateAuthorizationRequest"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x19 u8 #x301) (buf1 #x19 u8 #x301))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::nas::IAuthorizationRequest"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 160 "RequiresUpdateNetworkServiceAccountIdTokenCache"
  :unserved t :firmware "15.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 161 "RequireReauthenticationOfNetworkServiceAccount"
  :unserved t :firmware "16.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 180 "GetRequestForNintendoAccountReauthentication"
  :unserved t :nosig t :firmware "18.0.0-19.0.1")

(defipc-command "nn::account::baas::IAdministrator" 181 "CreateProcedureToReauthenticateNintendoAccount"
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 182 "ResumeProcedureToReauthenticateNintendoAccount"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 200 "IsRegistered"
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 201 "RegisterAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 202 "UnregisterAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 203 "DeleteRegistrationInfoLocally"
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 204 "UnregisterDeviceAsync"
  :unserved t :nosig t :firmware "19.0.0-19.0.1")

(defipc-command "nn::account::baas::IAdministrator" 220 "SynchronizeProfileAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 221 "UploadProfileAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 222 "SynchronizeProfileAsyncIfSecondsElapsed"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 223 "DownloadProfileAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 251 "CreateProcedureToLinkWithNintendoAccount"
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForNintendoAccountLinkage"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 252 "ResumeProcedureToLinkWithNintendoAccount"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForNintendoAccountLinkage"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 255 "CreateProcedureToUpdateLinkageStateOfNintendoAccount"
  :out-objects ((out-obj0 "nn::account::http::IOAuthProcedure"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 256 "ResumeProcedureToUpdateLinkageStateOfNintendoAccount"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::http::IOAuthProcedure"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 260 "CreateProcedureToLinkNnidWithNintendoAccount"
  :out-objects ((out-obj0 "nn::account::http::IOAuthProcedure"))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 261 "ResumeProcedureToLinkNnidWithNintendoAccount"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::http::IOAuthProcedure"))
  :unserved t :firmware "3.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 280 "ProxyProcedureToAcquireApplicationAuthorizationForNintendoAccount"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::http::IOAuthProcedure"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 290 "GetRequestForNintendoAccountUserResourceView"
  :buffers ((buf0 #x1A))
  :unserved t :firmware "8.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 291 "GetRequestForAnalyticsOptIn"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x1A))
  :unserved t :firmware "21.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 300 "TryRecoverNintendoAccountUserStateAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  :unserved t :firmware "6.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 400 "IsServiceEntryRequirementCacheRefreshRequiredForOnlinePlay"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  :unserved t :firmware "6.1.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 401 "RefreshServiceEntryRequirementCacheForOnlinePlayAsync"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  :unserved t :firmware "6.1.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 900 "GetAuthenticationInfoForWin"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 901 "ImportAsyncForWin"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  :unserved t :firmware "9.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 997 "DebugUnlinkNintendoAccountAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IAdministrator" 998 "DebugSetAvailabilityErrorDetail"
  :args ((in-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IManagerForSystemService" 100 "SetSystemProgramIdentification"
  :args ((pid pid))
  :buffers ((buf0 #x19 u8 #x301))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IManagerForSystemService" 101 "RefreshNotificationTokenAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IManagerForSystemService" 110 "GetServiceEntryRequirementCacheForLogin"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IManagerForSystemService" 111 "InvalidateServiceEntryRequirementCache"
  :args ((in-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IManagerForSystemService" 113 "GetServiceEntryRequirementCacheForOnlinePlay"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IManagerForSystemService" 120 "GetNintendoAccountId"
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IManagerForSystemService" 121 "CalculateNintendoAccountAuthenticationFingerprint"
  :outs ((out-raw (bytes #x20 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IManagerForSystemService" 130 "GetNintendoAccountUserResourceCache"
  :buffers ((buf0 #x1A) (buf1 #x6))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IManagerForSystemService" 131 "RefreshNintendoAccountUserResourceCacheAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IManagerForSystemService" 132 "RefreshNintendoAccountUserResourceCacheAsyncIfSecondsElapsed"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IManagerForSystemService" 133 "GetNintendoAccountVerificationUrlCache"
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IManagerForSystemService" 134 "RefreshNintendoAccountVerificationUrlCacheAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IManagerForSystemService" 135 "RefreshNintendoAccountVerificationUrlCacheAsyncIfSecondsElapsed"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IManagerForSystemService" 136 "GetNintendoAccountUserResourceCache_136"
  :buffers ((buf0 #x1A) (buf1 #x6))
  :outs ((out-raw (bytes #x8 8)))
  :unserved t :firmware "19.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IManagerForSystemService" 140 "GetNetworkServiceLicenseCache"
  :outs ((out-raw (bytes #x10 8)))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IManagerForSystemService" 142 "RefreshNetworkServiceLicenseCacheAsyncIfSecondsElapsed"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IManagerForSystemService" 150 "CreateAuthorizationRequest"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x19 u8 #x301) (buf1 #x19 u8 #x301))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::nas::IAuthorizationRequest"))
  :unserved t :firmware "0.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IManagerForSystemService" 160 "RequiresUpdateNetworkServiceAccountIdTokenCache"
  :unserved t :firmware "15.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IManagerForSystemService" 161 "RequireReauthenticationOfNetworkServiceAccount"
  :unserved t :firmware "16.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IManagerForSystemService" 180 "GetRequestForNintendoAccountReauthentication"
  :unserved t :nosig t :firmware "18.0.0-19.0.1")

(defipc-command "nn::account::baas::IManagerForSystemService" 181 "CreateProcedureToReauthenticateNintendoAccount"
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::baas::IManagerForSystemService" 182 "ResumeProcedureToReauthenticateNintendoAccount"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  :unserved t :firmware "20.0.0+" :layout "ns1/23.0.1")

(defipc-command "nn::account::detail::IAsyncNetworkServiceLicenseKindContext" 0 "GetSystemEvent"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::account::detail::IAsyncNetworkServiceLicenseKindContext" 1 "Cancel"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::account::detail::IAsyncNetworkServiceLicenseKindContext" 2 "HasDone"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::account::detail::IAsyncNetworkServiceLicenseKindContext" 3 "GetResult"
  :unserved t :nosig t :firmware "0.0.0+")

(defipc-command "nn::account::detail::IAsyncNetworkServiceLicenseKindContext" 100 "GetNetworkServiceLicenseKind"
  :unserved t :nosig t :firmware "0.0.0+")
