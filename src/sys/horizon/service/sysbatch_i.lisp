;;;; sysbatch_i.lisp - Batch I promoted Horizon IPC system services across nx and ounce.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: HLE state and offline/default responses across 44 service families promoted from service/stubs.

(in-package :sys.horizon.service)

;;; ---- shared helpers -----------------------------------------------------------------------------

(defmacro si-seq (&rest forms)
  "evaluate handle/object allocation FORMS sequentially, stopping at first error"
  (let ((rc (gensym "RC")) (form 'rc-ok))
    (dolist (f (reverse forms))
      (setq form `(let ((,rc ,f))
                    (declare (type (unsigned-byte 32) ,rc))
                    (if (= ,rc rc-ok) ,form ,rc))))
    form))

;;; ---- shared HLE state ---------------------------------------------------------------------------

(declaim
  (type (unsigned-byte 8) *si-audctl-automute* *si-bgtc-half-awake* *si-bgtc-sleep-unsup* *si-bgtc-stay-half* *si-bpc-rtc-reset* *si-psm-charging-en* *si-psm-power-emu* *si-psm-fast-chg* *si-btm-radio-on* *si-omm-op-mode* *si-set-bt-en* *si-set-wlan-en* *si-set-nfc-en* *si-set-auto-upd* *si-kv-1* *si-kv-2* *si-kv-9* *si-kv-11* *si-kv-14* *si-kv-17* *si-kv-19* *si-kv-23* *si-kv-24* *si-kv-25* *si-kv-26* *si-kv-27* *si-kv-28* *si-kv-29* *si-kv-34* *si-kv-35* *si-kv-40* *si-kv-42* *si-kv-43* *si-kv-44* *si-kv-46* *si-kv-48* *si-kv-49* *si-kv-50* *si-kv-51* *si-kv-54* *si-kv-56* *si-kv-59* *si-kv-63* *si-kv-67* *si-kv-68* *si-kv-70* *si-kv-71* *si-kv-73* *si-kv-78* *si-kv-80* *si-kv-81* *si-kv-82* *si-kv-83* *si-kv-84* *si-kv-85* *si-kv-86*)
  (type (unsigned-byte 32) *si-audctl-master-vol* *si-audctl-target* *si-bgtc-task-interval* *si-fs-access-log* *si-gpio-dir* *si-set-color-set* *si-lm-dest* *si-kv-3* *si-kv-4* *si-kv-5* *si-kv-6* *si-kv-7* *si-kv-8* *si-kv-10* *si-kv-12* *si-kv-13* *si-kv-18* *si-kv-20* *si-kv-21* *si-kv-22* *si-kv-30* *si-kv-31* *si-kv-32* *si-kv-33* *si-kv-37* *si-kv-39* *si-kv-45* *si-kv-52* *si-kv-53* *si-kv-55* *si-kv-57* *si-kv-58* *si-kv-60* *si-kv-61* *si-kv-64* *si-kv-65* *si-kv-66* *si-kv-69* *si-kv-72* *si-kv-74* *si-kv-75* *si-kv-76* *si-kv-79* *si-kv-87* *si-kv-88* *si-kv-89* *si-kv-90* *si-kv-91* *si-kv-92* *si-kv-93*)
  (type (unsigned-byte 64) *si-kv-15* *si-kv-16* *si-kv-36* *si-kv-38* *si-kv-41* *si-kv-47* *si-kv-62* *si-kv-77*)
)

(defparameter *si-audctl-master-vol* #x3F800000)
(defparameter *si-audctl-automute* 0)
(defparameter *si-audctl-target* 1)
(defparameter *si-bgtc-half-awake* 0)
(defparameter *si-bgtc-sleep-unsup* 0)
(defparameter *si-bgtc-task-interval* 0)
(defparameter *si-bgtc-stay-half* 0)
(defparameter *si-bpc-rtc-reset* 0)
(defparameter *si-psm-charging-en* 1)
(defparameter *si-psm-power-emu* 0)
(defparameter *si-psm-fast-chg* 1)
(defparameter *si-btm-radio-on* 1)
(defparameter *si-fs-access-log* 0)
(defparameter *si-gpio-dir* 0)
(defparameter *si-omm-op-mode* 0)
(defparameter *si-set-color-set* 0)
(defparameter *si-set-bt-en* 1)
(defparameter *si-set-wlan-en* 1)
(defparameter *si-set-nfc-en* 1)
(defparameter *si-set-auto-upd* 1)
(defparameter *si-lm-dest* 0)
(defparameter *si-kv-1* 0)
(defparameter *si-kv-2* 0)
(defparameter *si-kv-3* 0)
(defparameter *si-kv-4* 0)
(defparameter *si-kv-5* 0)
(defparameter *si-kv-6* 0)
(defparameter *si-kv-7* 0)
(defparameter *si-kv-8* 0)
(defparameter *si-kv-9* 0)
(defparameter *si-kv-10* 0)
(defparameter *si-kv-11* 0)
(defparameter *si-kv-12* 0)
(defparameter *si-kv-13* 0)
(defparameter *si-kv-14* 0)
(defparameter *si-kv-15* 0)
(defparameter *si-kv-16* 0)
(defparameter *si-kv-17* 0)
(defparameter *si-kv-18* 0)
(defparameter *si-kv-19* 0)
(defparameter *si-kv-20* 0)
(defparameter *si-kv-21* 0)
(defparameter *si-kv-22* 0)
(defparameter *si-kv-23* 0)
(defparameter *si-kv-24* 0)
(defparameter *si-kv-25* 0)
(defparameter *si-kv-26* 0)
(defparameter *si-kv-27* 0)
(defparameter *si-kv-28* 0)
(defparameter *si-kv-29* 0)
(defparameter *si-kv-30* 0)
(defparameter *si-kv-31* 0)
(defparameter *si-kv-32* 0)
(defparameter *si-kv-33* 0)
(defparameter *si-kv-34* 0)
(defparameter *si-kv-35* 0)
(defparameter *si-kv-36* 0)
(defparameter *si-kv-37* 0)
(defparameter *si-kv-38* 0)
(defparameter *si-kv-39* 0)
(defparameter *si-kv-40* 0)
(defparameter *si-kv-41* 0)
(defparameter *si-kv-42* 0)
(defparameter *si-kv-43* 0)
(defparameter *si-kv-44* 0)
(defparameter *si-kv-45* 0)
(defparameter *si-kv-46* 0)
(defparameter *si-kv-47* 0)
(defparameter *si-kv-48* 0)
(defparameter *si-kv-49* 0)
(defparameter *si-kv-50* 0)
(defparameter *si-kv-51* 0)
(defparameter *si-kv-52* 0)
(defparameter *si-kv-53* 0)
(defparameter *si-kv-54* 0)
(defparameter *si-kv-55* 0)
(defparameter *si-kv-56* 0)
(defparameter *si-kv-57* 0)
(defparameter *si-kv-58* 0)
(defparameter *si-kv-59* 0)
(defparameter *si-kv-60* 0)
(defparameter *si-kv-61* 0)
(defparameter *si-kv-62* 0)
(defparameter *si-kv-63* 0)
(defparameter *si-kv-64* 0)
(defparameter *si-kv-65* 0)
(defparameter *si-kv-66* 0)
(defparameter *si-kv-67* 0)
(defparameter *si-kv-68* 0)
(defparameter *si-kv-69* 0)
(defparameter *si-kv-70* 0)
(defparameter *si-kv-71* 0)
(defparameter *si-kv-72* 0)
(defparameter *si-kv-73* 0)
(defparameter *si-kv-74* 0)
(defparameter *si-kv-75* 0)
(defparameter *si-kv-76* 0)
(defparameter *si-kv-77* 0)
(defparameter *si-kv-78* 0)
(defparameter *si-kv-79* 0)
(defparameter *si-kv-80* 0)
(defparameter *si-kv-81* 0)
(defparameter *si-kv-82* 0)
(defparameter *si-kv-83* 0)
(defparameter *si-kv-84* 0)
(defparameter *si-kv-85* 0)
(defparameter *si-kv-86* 0)
(defparameter *si-kv-87* 0)
(defparameter *si-kv-88* 0)
(defparameter *si-kv-89* 0)
(defparameter *si-kv-90* 0)
(defparameter *si-kv-91* 0)
(defparameter *si-kv-92* 0)
(defparameter *si-kv-93* 0)

(defun sysbatch-i-reset ()
  "reset Batch I system service state at boot (services-reset, hooks.lisp)"
  (setq *si-audctl-master-vol* #x3F800000 *si-audctl-automute* 0 *si-audctl-target* 1 *si-bgtc-half-awake* 0 *si-bgtc-sleep-unsup* 0 *si-bgtc-task-interval* 0 *si-bgtc-stay-half* 0 *si-bpc-rtc-reset* 0 *si-psm-charging-en* 1 *si-psm-power-emu* 0 *si-psm-fast-chg* 1 *si-btm-radio-on* 1 *si-fs-access-log* 0 *si-gpio-dir* 0 *si-omm-op-mode* 0 *si-set-color-set* 0)
  (setq *si-set-bt-en* 1 *si-set-wlan-en* 1 *si-set-nfc-en* 1 *si-set-auto-upd* 1 *si-lm-dest* 0 *si-kv-1* 0 *si-kv-2* 0 *si-kv-3* 0 *si-kv-4* 0 *si-kv-5* 0 *si-kv-6* 0 *si-kv-7* 0 *si-kv-8* 0 *si-kv-9* 0 *si-kv-10* 0 *si-kv-11* 0)
  (setq *si-kv-12* 0 *si-kv-13* 0 *si-kv-14* 0 *si-kv-15* 0 *si-kv-16* 0 *si-kv-17* 0 *si-kv-18* 0 *si-kv-19* 0 *si-kv-20* 0 *si-kv-21* 0 *si-kv-22* 0 *si-kv-23* 0 *si-kv-24* 0 *si-kv-25* 0 *si-kv-26* 0 *si-kv-27* 0)
  (setq *si-kv-28* 0 *si-kv-29* 0 *si-kv-30* 0 *si-kv-31* 0 *si-kv-32* 0 *si-kv-33* 0 *si-kv-34* 0 *si-kv-35* 0 *si-kv-36* 0 *si-kv-37* 0 *si-kv-38* 0 *si-kv-39* 0 *si-kv-40* 0 *si-kv-41* 0 *si-kv-42* 0 *si-kv-43* 0)
  (setq *si-kv-44* 0 *si-kv-45* 0 *si-kv-46* 0 *si-kv-47* 0 *si-kv-48* 0 *si-kv-49* 0 *si-kv-50* 0 *si-kv-51* 0 *si-kv-52* 0 *si-kv-53* 0 *si-kv-54* 0 *si-kv-55* 0 *si-kv-56* 0 *si-kv-57* 0 *si-kv-58* 0 *si-kv-59* 0)
  (setq *si-kv-60* 0 *si-kv-61* 0 *si-kv-62* 0 *si-kv-63* 0 *si-kv-64* 0 *si-kv-65* 0 *si-kv-66* 0 *si-kv-67* 0 *si-kv-68* 0 *si-kv-69* 0 *si-kv-70* 0 *si-kv-71* 0 *si-kv-72* 0 *si-kv-73* 0 *si-kv-74* 0 *si-kv-75* 0)
  (setq *si-kv-76* 0 *si-kv-77* 0 *si-kv-78* 0 *si-kv-79* 0 *si-kv-80* 0 *si-kv-81* 0 *si-kv-82* 0 *si-kv-83* 0 *si-kv-84* 0 *si-kv-85* 0 *si-kv-86* 0 *si-kv-87* 0 *si-kv-88* 0 *si-kv-89* 0 *si-kv-90* 0 *si-kv-91* 0)
  (setq *si-kv-92* 0 *si-kv-93* 0)
  nil)

;;; ---- new IPC interfaces promoted from stubs -----------------------------------------------------

(defipc-interface "nn::account::IAccountEntityServiceForAccountPolicy" :prefix "si-accou-iaccounten" :services ("acc:e") :fallback "stub_ok")
(defipc-interface "nn::account::IAccountEntityServiceForApplication" :prefix "si-accou-iaccounten-2" :fallback "stub_ok")
(defipc-interface "nn::account::IAccountServiceForSystemServiceWithProfileEditor" :prefix "si-accou-iaccountse" :services ("acc:e:u2") :fallback "stub_ok")
(defipc-interface "nn::account::IBaasAccessTokenAccessor" :prefix "si-accou-ibaasacces" :services ("acc:aa") :fallback "stub_ok")
(defipc-interface "nn::account::baas::IAsyncContextForLoginForOnlinePlay" :prefix "si-accou-iasynccont" :fallback "stub_ok")
(defipc-interface "nn::account::baas::IFloatingRegistrationRequest" :prefix "si-accou-ifloatingr" :fallback "stub_ok")
(defipc-interface "nn::account::baas::IGuestLoginRequest" :prefix "si-accou-iguestlogi" :fallback "stub_ok")
(defipc-interface "nn::account::detail::INotifier" :prefix "si-accou-inotifier" :fallback "stub_ok")
(defipc-interface "nn::account::detail::ISessionObject" :prefix "si-accou-isessionob" :fallback "stub_ok")
(defipc-interface "nn::account::detail::IUserStateManager" :prefix "si-accou-iuserstate" :fallback "stub_ok")
(defipc-interface "nn::account::http::IOAuthProcedure" :prefix "si-accou-ioauthproc" :fallback "stub_ok")
(defipc-interface "nn::account::nas::IAuthorizationRequest" :prefix "si-accou-iauthoriza" :fallback "stub_ok")
(defipc-interface "nn::account::nas::IOAuthProcedureForExternalNsa" :prefix "si-accou-ioauthproc-2" :fallback "stub_ok")
(defipc-interface "nn::account::nas::IOAuthProcedureForNintendoAccountLinkage" :prefix "si-accou-ioauthproc-3" :fallback "stub_ok")
(defipc-interface "nn::account::nas::IOAuthProcedureForUserRegistration" :prefix "si-accou-ioauthproc-4" :fallback "stub_ok")
(defipc-interface "nn::am::service::IApmManager" :prefix "si-am-iapmmanage" :fallback "stub_ok")
(defipc-interface "nn::am::service::IApmSession" :prefix "si-am-iapmsessio" :fallback "stub_ok")
(defipc-interface "nn::am::service::IAppletAccessor" :prefix "si-am-iappletacc" :fallback "stub_ok")
(defipc-interface "nn::am::service::IAppletAlternativeFunctions" :prefix "si-am-iappletalt" :fallback "stub_ok")
(defipc-interface "nn::am::service::IAppletCommonFunctions" :prefix "si-am-iappletcom" :fallback "stub_ok")
(defipc-interface "nn::am::service::IApplicationAccessor" :prefix "si-am-iapplicati" :fallback "stub_ok")
(defipc-interface "nn::am::service::IApplicationCreator" :prefix "si-am-iapplicati-2" :fallback "stub_ok")
(defipc-interface "nn::am::service::IApplicationObserver" :prefix "si-am-iapplicati-3" :fallback "stub_ok")
(defipc-interface "nn::am::service::ICradleFirmwareUpdater" :prefix "si-am-icradlefir" :fallback "stub_ok")
(defipc-interface "nn::am::service::IGlobalStateController" :prefix "si-am-iglobalsta" :fallback "stub_ok")
(defipc-interface "nn::am::service::IHomeMenuFunctions" :prefix "si-am-ihomemenuf" :fallback "stub_ok")
(defipc-interface "nn::am::service::ILibraryAppletProxy" :prefix "si-am-ilibraryap" :fallback "stub_ok")
(defipc-interface "nn::am::service::ILibraryAppletSelfAccessor" :prefix "si-am-ilibraryap-2" :fallback "stub_ok")
(defipc-interface "nn::am::service::IMovieWriter" :prefix "si-am-imoviewrit" :fallback "stub_ok")
(defipc-interface "nn::am::service::INotificationReceiver" :prefix "si-am-inotificat" :fallback "stub_ok")
(defipc-interface "nn::am::service::INotificationSender" :prefix "si-am-inotificat-2" :fallback "stub_ok")
(defipc-interface "nn::am::service::INxCompatApplicationFunctions" :prefix "si-am-inxcompata" :fallback "stub_ok")
(defipc-interface "nn::am::service::IOverlayAppletProxy" :prefix "si-am-ioverlayap" :fallback "stub_ok")
(defipc-interface "nn::am::service::IOverlayFunctions" :prefix "si-am-ioverlayfu" :fallback "stub_ok")
(defipc-interface "nn::am::service::ISenderService" :prefix "si-am-isenderser" :fallback "stub_ok")
(defipc-interface "nn::am::service::IStorageChannel" :prefix "si-am-istoragech" :fallback "stub_ok")
(defipc-interface "nn::am::service::ISystemAppletControllerForDebug" :prefix "si-am-isystemapp" :fallback "stub_ok")
(defipc-interface "nn::am::service::ISystemAppletProxy" :prefix "si-am-isystemapp-2" :fallback "stub_ok")
(defipc-interface "nn::bcat::ipc::IBcatService" :prefix "si-bcat-ibcatservi" :fallback "stub_ok")
(defipc-interface "nn::bcat::ipc::IDeliveryCacheDirectoryService" :prefix "si-bcat-ideliveryc" :fallback "stub_ok")
(defipc-interface "nn::bcat::ipc::IDeliveryCacheFileService" :prefix "si-bcat-ideliveryc-2" :fallback "stub_ok")
(defipc-interface "nn::bcat::ipc::IDeliveryCacheProgressService" :prefix "si-bcat-ideliveryc-3" :fallback "stub_ok")
(defipc-interface "nn::bcat::ipc::IDeliveryCacheStorageService" :prefix "si-bcat-ideliveryc-4" :fallback "stub_ok")
(defipc-interface "nn::bcat::ipc::IDeliveryTaskSuspensionService" :prefix "si-bcat-ideliveryt" :fallback "stub_ok")
(defipc-interface "nn::bcat::ipc::INotifierService" :prefix "si-bcat-inotifiers" :fallback "stub_ok")
(defipc-interface "nn::bluetooth::IBluetoothUser" :prefix "si-bluet-ibluetooth" :fallback "stub_ok")
(defipc-interface "nn::btm::IBtm" :prefix "si-btm-ibtm" :fallback "stub_ok")
(defipc-interface "nn::btm::IBtmDebug" :prefix "si-btm-ibtmdebug" :services ("btm:dbg") :fallback "stub_ok")
(defipc-interface "nn::btm::IBtmSystem" :prefix "si-btm-ibtmsystem" :services ("btm:sys") :fallback "stub_ok")
(defipc-interface "nn::btm::IBtmSystemCore" :prefix "si-btm-ibtmsystem-2" :fallback "stub_ok")
(defipc-interface "nn::capsrv::sf::IAlbumAccessorService" :prefix "si-capsr-ialbumacce" :fallback "stub_ok")
(defipc-interface "nn::capsrv::sf::IAlbumAccessorSession" :prefix "si-capsr-ialbumacce-2" :fallback "stub_ok")
(defipc-interface "nn::capsrv::sf::IAlbumControlSession" :prefix "si-capsr-ialbumcont" :fallback "stub_ok")
(defipc-interface "nn::capsrv::sf::IScreenShotService" :prefix "si-capsr-iscreensho" :fallback "stub_ok")
(defipc-interface "nn::es::IActiveRightsContext" :prefix "si-es-iactiverig" :fallback "stub_ok")
(defipc-interface "nn::es::detail::IAsyncValue" :prefix "si-es-iasyncvalu" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataChunkExporter" :prefix "si-fssrv-isavedatac" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataChunkImporter" :prefix "si-fssrv-isavedatac-2" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataChunkIterator" :prefix "si-fssrv-isavedatac-3" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataDivisionExporter" :prefix "si-fssrv-isavedatad" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataDivisionImporter" :prefix "si-fssrv-isavedatad-2" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataExporter" :prefix "si-fssrv-isavedatae" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataImporter" :prefix "si-fssrv-isavedatai" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataMover" :prefix "si-fssrv-isavedatam" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataTransferManager" :prefix "si-fssrv-isavedatat" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataTransferManagerForRepair" :prefix "si-fssrv-isavedatat-2" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair" :prefix "si-fssrv-isavedatat-3" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" :prefix "si-fssrv-isavedatat-4" :fallback "stub_ok")
(defipc-interface "nn::fssrv::sf::IWiper" :prefix "si-fssrv-iwiper" :fallback "stub_ok")
(defipc-interface "nn::gpio::IManager" :prefix "si-gpio-imanager" :fallback "stub_ok")
(defipc-interface "nn::gpio::IPadSession" :prefix "si-gpio-ipadsessio" :fallback "stub_ok")
(defipc-interface "nn::grcsrv::IMovieWriter" :prefix "si-grcsr-imoviewrit" :fallback "stub_ok")
(defipc-interface "nn::grcsrv::IRemoteVideoTransfer" :prefix "si-grcsr-iremotevid" :services ("grc:d") :fallback "stub_ok")
(defipc-interface "nn::hid::IHidDebugServer" :prefix "si-hid-ihiddebugs" :services ("hid:dbg") :fallback "stub_ok")
(defipc-interface "nn::lp2p::detail::ISfService" :prefix "si-lp2p-isfservice" :fallback "stub_ok")
(defipc-interface "nn::lp2p::detail::ISfServiceCreator" :prefix "si-lp2p-isfservice-2" :fallback "stub_ok")
(defipc-interface "nn::lp2p::detail::ISfServiceMonitor" :prefix "si-lp2p-isfservice-3" :fallback "stub_ok")
(defipc-interface "nn::lp2p::monitor::detail::ISfMonitorService" :prefix "si-lp2p-isfmonitor" :fallback "stub_ok")
(defipc-interface "nn::lp2p::monitor::detail::ISfMonitorServiceCreator" :prefix "si-lp2p-isfmonitor-2" :services ("lp2p:m") :fallback "stub_ok")
(defipc-interface "nn::migration::detail::IAsyncContext" :prefix "si-migra-iasynccont" :fallback "stub_ok")
(defipc-interface "nn::migration::savedata::IClient" :prefix "si-migra-iclient" :fallback "stub_ok")
(defipc-interface "nn::migration::savedata::IServer" :prefix "si-migra-iserver" :fallback "stub_ok")
(defipc-interface "nn::migration::user::IClient" :prefix "si-migra-iclient-2" :fallback "stub_ok")
(defipc-interface "nn::migration::user::IServer" :prefix "si-migra-iserver-2" :fallback "stub_ok")
(defipc-interface "nn::migration::user::IService" :prefix "si-migra-iservice" :fallback "stub_ok")
(defipc-interface "nn::ndrm::low::detail::INdrmLowAdminInterface" :prefix "si-ndrm-indrmlowad" :services ("ndrm:la") :fallback "stub_ok")
(defipc-interface "nn::ndrm::low::detail::INdrmLowUserInterface" :prefix "si-ndrm-indrmlowus" :services ("ndrm:lu") :fallback "stub_ok")
(defipc-interface "nn::nfp::detail::IDebug" :prefix "si-nfp-idebug" :fallback "stub_ok")
(defipc-interface "nn::nfp::detail::IDebugManager" :prefix "si-nfp-idebugmana" :fallback "stub_ok")
(defipc-interface "nn::nfp::detail::ISystem" :prefix "si-nfp-isystem" :fallback "stub_ok")
(defipc-interface "nn::nfp::detail::ISystemManager" :prefix "si-nfp-isystemman" :fallback "stub_ok")
(defipc-interface "nn::ngc::t::detail::IService" :prefix "si-ngc-iservice" :fallback "stub_ok")
(defipc-interface "nn::nim::detail::IAsyncData" :prefix "si-nim-iasyncdata" :fallback "stub_ok")
(defipc-interface "nn::nim::detail::IAsyncProgressResult" :prefix "si-nim-iasyncprog" :fallback "stub_ok")
(defipc-interface "nn::nim::detail::IAsyncResult" :prefix "si-nim-iasyncresu" :fallback "stub_ok")
(defipc-interface "nn::nim::detail::IAsyncValue" :prefix "si-nim-iasyncvalu" :fallback "stub_ok")
(defipc-interface "nn::nim::detail::INetworkInstallManager" :prefix "si-nim-inetworkin" :fallback "stub_ok")
(defipc-interface "nn::nim::detail::IShopServiceAccessSystemInterface" :prefix "si-nim-ishopservi" :services ("nim:ecas") :fallback "stub_ok")
(defipc-interface "nn::nim::detail::IShopServiceAsync" :prefix "si-nim-ishopservi-2" :fallback "stub_ok")
(defipc-interface "nn::nim::detail::IShopServiceManager" :prefix "si-nim-ishopservi-3" :services ("nim:shp") :fallback "stub_ok")
(defipc-interface "nn::npns::IFuture" :prefix "si-npns-ifuture" :fallback "stub_ok")
(defipc-interface "nn::npns::ISubscriptionUpdateNotifier" :prefix "si-npns-isubscript" :fallback "stub_ok")
(defipc-interface "nn::olsc::srv::IAsyncDataTransferPolicyRequest" :prefix "si-olsc-iasyncdata" :fallback "stub_ok")
(defipc-interface "nn::olsc::srv::IAsyncListData" :prefix "si-olsc-iasynclist" :fallback "stub_ok")
(defipc-interface "nn::olsc::srv::IAsyncTransferRequest" :prefix "si-olsc-iasynctran" :fallback "stub_ok")
(defipc-interface "nn::olsc::srv::IDaemonController" :prefix "si-olsc-idaemoncon" :fallback "stub_ok")
(defipc-interface "nn::olsc::srv::IForbiddenSaveDataIndication" :prefix "si-olsc-iforbidden" :fallback "stub_ok")
(defipc-interface "nn::olsc::srv::INativeHandleHolder" :prefix "si-olsc-inativehan" :fallback "stub_ok")
(defipc-interface "nn::olsc::srv::IOlscServiceForSystemService" :prefix "si-olsc-iolscservi" :services ("olsc:s") :fallback "stub_ok")
(defipc-interface "nn::olsc::srv::IRemoteStorageController" :prefix "si-olsc-iremotesto" :fallback "stub_ok")
(defipc-interface "nn::olsc::srv::ITransferTaskListController" :prefix "si-olsc-itransfert" :fallback "stub_ok")
(defipc-interface "nn::omm::detail::ICradleFirmwareUpdater" :prefix "si-omm-icradlefir" :fallback "stub_ok")
(defipc-interface "nn::omm::srv::IDisplayLayerControl" :prefix "si-omm-idisplayla" :fallback "stub_ok")
(defipc-interface "nn::pl::detail::IPlatformServiceManagerForSystem" :prefix "si-pl-iplatforms" :fallback "stub_ok")
(defipc-interface "nn::pl::sharedresource::detail::IPlatformSharedResourceManager" :prefix "si-pl-iplatforms-2" :fallback "stub_ok")
(defipc-interface "nn::settings::IFactorySettingsServer" :prefix "si-setti-ifactoryse" :services ("set:cal") :fallback "stub_ok")
(defipc-interface "nn::settings::IFirmwareDebugSettingsServer" :prefix "si-setti-ifirmwared" :services ("set:fd") :fallback "stub_ok")
(defipc-interface "nn::settings::ISettingsItemKeyIterator" :prefix "si-setti-isettingsi" :fallback "stub_ok")
(defipc-interface "nn::spl::detail::ICryptoInterface" :prefix "si-spl-icryptoint" :fallback "stub_ok")
(defipc-interface "nn::spl::detail::IEsInterface" :prefix "si-spl-iesinterfa" :services ("spl:es") :fallback "stub_ok")
(defipc-interface "nn::spl::detail::IFsInterface" :prefix "si-spl-ifsinterfa" :services ("spl:fs") :fallback "stub_ok")
(defipc-interface "nn::spl::detail::IManuInterface" :prefix "si-spl-imanuinter" :services ("spl:manu") :fallback "stub_ok")
(defipc-interface "nn::spl::detail::ISslInterface" :prefix "si-spl-isslinterf" :services ("spl:ssl") :fallback "stub_ok")
(defipc-interface "nn::srepo::detail::ipc::ISyslogLogger" :prefix "si-srepo-isysloglog" :fallback "stub_ok")
(defipc-interface "nn::usb::ds::IDsEndpoint" :prefix "si-usb-idsendpoin" :fallback "stub_ok")
(defipc-interface "nn::usb::ds::IDsInterface" :prefix "si-usb-idsinterfa" :fallback "stub_ok")
(defipc-interface "nn::usb::ds::IDsRootSession" :prefix "si-usb-idsrootses" :fallback "stub_ok")
(defipc-interface "nn::usb::ds::IDsService" :prefix "si-usb-idsservice" :fallback "stub_ok")
(defipc-interface "nn::usb::hs::IClientEpSession" :prefix "si-usb-iclienteps" :fallback "stub_ok")
(defipc-interface "nn::usb::hs::IClientIfSession" :prefix "si-usb-iclientifs" :fallback "stub_ok")
(defipc-interface "nn::usb::hs::IClientRootSession" :prefix "si-usb-iclientroo" :services ("usb:hs") :fallback "stub_ok")
(defipc-interface "nn::usb::pd::detail::IPdCradleManager" :prefix "si-usb-ipdcradlem" :services ("usb:pd:c") :fallback "stub_ok")
(defipc-interface "nn::usb::pd::detail::IPdCradleSession" :prefix "si-usb-ipdcradles" :fallback "stub_ok")
(defipc-interface "nn::usb::pd::detail::IPdManager" :prefix "si-usb-ipdmanager" :services ("usb:pd") :fallback "stub_ok")
(defipc-interface "nn::usb::pd::detail::IPdSession" :prefix "si-usb-ipdsession" :fallback "stub_ok")
(defipc-interface "nn::usb::pm::IPmMainService" :prefix "si-usb-ipmmainser" :fallback "stub_ok")
(defipc-interface "nn::usb::pm::IPmObserverService" :prefix "si-usb-ipmobserve" :services ("usb:obsv") :fallback "stub_ok")
(defipc-interface "nn::usb::qdb::IQdbManager" :prefix "si-usb-iqdbmanage" :services ("usb:qdb") :fallback "stub_ok")
(defipc-interface "nn::wlan::detail::IGeneralServiceCreator" :prefix "si-wlan-igeneralse" :fallback "stub_ok")
(defipc-interface "nn::wlan::detail::IPrivateServiceCreator" :prefix "si-wlan-iprivatese" :services ("wlan:p") :fallback "stub_ok")
(defipc-interface "nn::wlan::detail::IPrivateWirelessCommunicationService" :prefix "si-wlan-iprivatewi" :fallback "stub_ok")
(defipc-interface "nn::wlan::detail::IWirelessCommunicationService" :prefix "si-wlan-iwirelessc" :fallback "stub_ok")
(defipc-interface "nns::nvdrv::INvDrvDebugFSServices" :prefix "si-nns-invdrvdebu" :fallback "stub_ok")
(defipc-interface "nv::gemcontrol::INvGemControl" :prefix "si-nv-invgemcont" :services ("nvgem:c") :fallback "stub_ok")
(defipc-interface "nv::gemcoredump::INvGemCoreDump" :prefix "si-nv-invgemcore" :services ("nvgem:cd") :fallback "stub_ok")

;;; ---- account (299 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 0 "GetUserCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 1 "GetUserExistence"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 2 "ListAllUsers"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 3 "ListOpenUsers"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 4 "GetLastOpenedUser"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 5 "GetProfile"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::profile::IProfile"))
  (sysmisc-give out-obj0 "nn::account::profile::IProfile"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 6 "GetProfileDigest"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 50 "IsUserRegistrationRequestPermitted"
  :args ((pid pid))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 51 "TrySelectUserWithoutInteractionDeprecated"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 52 "TrySelectUserWithoutInteraction"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 99 "DebugActivateOpenContextRetention"
  :out-objects ((out-obj0 "nn::account::detail::ISessionObject"))
  (sysmisc-give out-obj0 "nn::account::detail::ISessionObject"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 100 "GetUserRegistrationNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 101 "GetUserStateChangeNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 102 "GetBaasAccountManagerForSystemService"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::baas::IManagerForSystemService"))
  (sysmisc-give out-obj0 "nn::account::baas::IManagerForSystemService"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 103 "GetBaasUserAvailabilityChangeNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 104 "GetProfileUpdateNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 105 "CheckNetworkServiceAvailabilityAsync"
  :args ((pid pid))
  :buffers ((buf0 #x19 u8 769))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 106 "GetProfileSyncNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 110 "StoreSaveDataThumbnail"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 111 "ClearSaveDataThumbnail"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 112 "LoadSaveDataThumbnail"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 113 "GetSaveDataThumbnailExistence"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 120 "ListOpenUsersInApplication"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 130 "ActivateOpenContextRetention"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::account::detail::ISessionObject"))
  (sysmisc-give out-obj0 "nn::account::detail::ISessionObject"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 140 "ListQualifiedUsers"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 151 "EnsureSignedDeviceIdentifierCacheForNintendoAccountAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 152 "LoadSignedDeviceIdentifierCacheForNintendoAccount"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 170 "GetNasOp2MembershipStateChangeNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 200 "BeginUserRegistration"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 201 "CompleteUserRegistration"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 202 "CancelUserRegistration"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 203 "DeleteUser"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 204 "SetUserPosition"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 205 "GetProfileEditor"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::profile::IProfileEditor"))
  (sysmisc-give out-obj0 "nn::account::profile::IProfileEditor"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 206 "CompleteUserRegistrationForcibly"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 210 "CreateFloatingRegistrationRequest"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::baas::IFloatingRegistrationRequest"))
  (sysmisc-give out-obj0 "nn::account::baas::IFloatingRegistrationRequest"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 211 "CreateProcedureToRegisterUserWithNintendoAccount"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 212 "ResumeProcedureToRegisterUserWithNintendoAccount"
  :args ((in-raw (bytes #x14 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 213 "CreateProcedureToCreateUserWithNintendoAccount"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 214 "ResumeProcedureToCreateUserWithNintendoAccount"
  :args ((in-raw (bytes #x14 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 215 "ResumeProcedureToCreateUserWithNintendoAccountAfterApplyResponse"
  :args ((in-raw (bytes #x14 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 230 "AuthenticateServiceAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 250 "GetBaasAccountAdministrator"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::baas::IAdministrator"))
  (sysmisc-give out-obj0 "nn::account::baas::IAdministrator"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 251 "SynchronizeNetworkServiceAccountsSnapshotAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 290 "ProxyProcedureForGuestLoginWithNintendoAccount"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForExternalNsa"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForExternalNsa"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 291 "ProxyProcedureForFloatingRegistrationWithNintendoAccount"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForExternalNsa"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForExternalNsa"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 292 "ProxyProcedureForDeviceMigrationAuthenticatingOperatingUser"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 293 "ProxyProcedureForDeviceMigrationDownload"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 299 "SuspendBackgroundDaemon"
  :out-objects ((out-obj0 "nn::account::detail::ISessionObject"))
  (sysmisc-give out-obj0 "nn::account::detail::ISessionObject"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 350 "CreateDeviceMigrationUserExportRequest"
  :args ((in-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 351 "UploadNasCredential"
  :args ((in-raw (bytes #x18 8)))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 352 "CreateDeviceMigrationUserImportRequest"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 353 "DeleteUserMigrationSaveData"
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 400 "SetPinCode"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 401 "GetPinCodeLength"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 403 "GetPinCodeParity"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 404 "VerifyPinCode"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 405 "IsPinCodeVerificationForbidden"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 410 "GetPinCodeErrorCount"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 413 "SetPinCodeErrorCount"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 420 "SetStartPenaltyTime"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 421 "GetStartPenaltyTime"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 900 "SetUserUnqualifiedForDebug"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 901 "UnsetUserUnqualifiedForDebug"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 902 "ListUsersUnqualifiedForDebug"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 910 "RefreshFirmwareSettingsForDebug"
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 997 "DebugInvalidateTokenCacheForUser"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 998 "DebugSetUserStateClose"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 999 "DebugSetUserStateOpen"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 1000 "CreateIAccountEntityServiceForApplication"
  :out-objects ((out-obj0 "nn::account::IAccountEntityServiceForApplication"))
  (sysmisc-give out-obj0 "nn::account::IAccountEntityServiceForApplication"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 1100 "CreateIUserStateManager"
  :out-objects ((out-obj0 "nn::account::detail::IUserStateManager"))
  (sysmisc-give out-obj0 "nn::account::detail::IUserStateManager"))

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 10050 "IsUserRegistrationRequestPermittedForAccountPolicy"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForAccountPolicy" 10105 "CheckNetworkServiceAvailabilityAsyncForAccountPolicy"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x19 u8 769))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountEntityServiceForApplication" 0 "GetUserCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 1 "GetUserExistence"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 2 "ListAllUsers"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 3 "ListOpenUsers"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 4 "GetLastOpenedUser"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 5 "GetProfile"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::profile::IProfile"))
  (sysmisc-give out-obj0 "nn::account::profile::IProfile"))

(defipc-command "nn::account::IAccountEntityServiceForApplication" 6 "GetProfileDigest"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 50 "IsUserRegistrationRequestPermitted"
  :args ((pid pid))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 51 "TrySelectUserWithoutInteractionDeprecated"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 52 "TrySelectUserWithoutInteraction"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 99 "DebugActivateOpenContextRetention"
  :out-objects ((out-obj0 "nn::account::detail::ISessionObject"))
  (sysmisc-give out-obj0 "nn::account::detail::ISessionObject"))

(defipc-command "nn::account::IAccountEntityServiceForApplication" 100 "InitializeApplicationInfoV0"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 101 "GetBaasAccountManagerForApplication"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::baas::IManagerForApplication"))
  (sysmisc-give out-obj0 "nn::account::baas::IManagerForApplication"))

(defipc-command "nn::account::IAccountEntityServiceForApplication" 102 "AuthenticateApplicationAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountEntityServiceForApplication" 103 "CheckNetworkServiceAvailabilityAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountEntityServiceForApplication" 110 "StoreSaveDataThumbnail"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 111 "ClearSaveDataThumbnail"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 120 "CreateGuestLoginRequest"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::baas::IGuestLoginRequest"))
  (sysmisc-give out-obj0 "nn::account::baas::IGuestLoginRequest"))

(defipc-command "nn::account::IAccountEntityServiceForApplication" 130 "LoadOpenContext"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::baas::IManagerForApplication"))
  (sysmisc-give out-obj0 "nn::account::baas::IManagerForApplication"))

(defipc-command "nn::account::IAccountEntityServiceForApplication" 131 "ListOpenContextStoredUsers"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 140 "InitializeApplicationInfoV1"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 141 "ListQualifiedUsers"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 150 "IsUserAccountSwitchLocked"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 160 "InitializeApplicationInfoV2"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 10050 "IsUserRegistrationRequestPermittedForAccountPolicy"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 10100 "InitializeApplicationInfoV0ForAccountPolicy"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 10140 "InitializeApplicationInfoV1ForAccountPolicy"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::account::IAccountEntityServiceForApplication" 10160 "InitializeApplicationInfoV2ForAccountPolicy"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 99 "DebugActivateOpenContextRetention"
  :out-objects ((out-obj0 "nn::account::detail::ISessionObject"))
  (sysmisc-give out-obj0 "nn::account::detail::ISessionObject"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 100 "GetUserRegistrationNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 101 "GetUserStateChangeNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 103 "GetBaasUserAvailabilityChangeNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 104 "GetProfileUpdateNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 105 "CheckNetworkServiceAvailabilityAsync"
  :args ((pid pid))
  :buffers ((buf0 #x19 u8 769))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 106 "GetProfileSyncNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 111 "ClearSaveDataThumbnail"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 112 "LoadSaveDataThumbnail"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 113 "GetSaveDataThumbnailExistence"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 120 "ListOpenUsersInApplication"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 130 "ActivateOpenContextRetention"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::account::detail::ISessionObject"))
  (sysmisc-give out-obj0 "nn::account::detail::ISessionObject"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 151 "EnsureSignedDeviceIdentifierCacheForNintendoAccountAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 152 "LoadSignedDeviceIdentifierCacheForNintendoAccount"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 170 "GetNasOp2MembershipStateChangeNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 202 "CancelUserRegistration"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 206 "CompleteUserRegistrationForcibly"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 210 "CreateFloatingRegistrationRequest"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::baas::IFloatingRegistrationRequest"))
  (sysmisc-give out-obj0 "nn::account::baas::IFloatingRegistrationRequest"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 211 "CreateProcedureToRegisterUserWithNintendoAccount"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 212 "ResumeProcedureToRegisterUserWithNintendoAccount"
  :args ((in-raw (bytes #x14 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 213 "CreateProcedureToCreateUserWithNintendoAccount"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 214 "ResumeProcedureToCreateUserWithNintendoAccount"
  :args ((in-raw (bytes #x14 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 215 "ResumeProcedureToCreateUserWithNintendoAccountAfterApplyResponse"
  :args ((in-raw (bytes #x14 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForUserRegistration"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 230 "AuthenticateServiceAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 251 "SynchronizeNetworkServiceAccountsSnapshotAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 290 "ProxyProcedureForGuestLoginWithNintendoAccount"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForExternalNsa"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForExternalNsa"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 291 "ProxyProcedureForFloatingRegistrationWithNintendoAccount"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::nas::IOAuthProcedureForExternalNsa"))
  (sysmisc-give out-obj0 "nn::account::nas::IOAuthProcedureForExternalNsa"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 292 "ProxyProcedureForDeviceMigrationAuthenticatingOperatingUser"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 293 "ProxyProcedureForDeviceMigrationDownload"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 299 "SuspendBackgroundDaemon"
  :out-objects ((out-obj0 "nn::account::detail::ISessionObject"))
  (sysmisc-give out-obj0 "nn::account::detail::ISessionObject"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 350 "CreateDeviceMigrationUserExportRequest"
  :args ((in-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 351 "UploadNasCredential"
  :args ((in-raw (bytes #x18 8)))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 352 "CreateDeviceMigrationUserImportRequest"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::account::IAccountServiceForAdministrator" 353 "DeleteUserMigrationSaveData"
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 400 "SetPinCode"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 403 "GetPinCodeParity"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 404 "VerifyPinCode"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 405 "IsPinCodeVerificationForbidden"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 410 "GetPinCodeErrorCount"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 413 "SetPinCodeErrorCount"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 420 "SetStartPenaltyTime"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 421 "GetStartPenaltyTime"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 900 "SetUserUnqualifiedForDebug"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 901 "UnsetUserUnqualifiedForDebug"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 902 "ListUsersUnqualifiedForDebug"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 910 "RefreshFirmwareSettingsForDebug"
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 997 "DebugInvalidateTokenCacheForUser"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 998 "DebugSetUserStateClose"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForAdministrator" 999 "DebugSetUserStateOpen"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForApplication" 99 "DebugActivateOpenContextRetention"
  :out-objects ((out-obj0 "nn::account::detail::ISessionObject"))
  (sysmisc-give out-obj0 "nn::account::detail::ISessionObject"))

(defipc-command "nn::account::IAccountServiceForApplication" 102 "AuthenticateApplicationAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountServiceForApplication" 103 "CheckNetworkServiceAvailabilityAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountServiceForApplication" 120 "CreateGuestLoginRequest"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::baas::IGuestLoginRequest"))
  (sysmisc-give out-obj0 "nn::account::baas::IGuestLoginRequest"))

(defipc-command "nn::account::IAccountServiceForSystemService" 99 "DebugActivateOpenContextRetention"
  :out-objects ((out-obj0 "nn::account::detail::ISessionObject"))
  (sysmisc-give out-obj0 "nn::account::detail::ISessionObject"))

(defipc-command "nn::account::IAccountServiceForSystemService" 100 "GetUserRegistrationNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForSystemService" 101 "GetUserStateChangeNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForSystemService" 103 "GetBaasUserAvailabilityChangeNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForSystemService" 104 "GetProfileUpdateNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForSystemService" 105 "CheckNetworkServiceAvailabilityAsync"
  :args ((pid pid))
  :buffers ((buf0 #x19 u8 769))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountServiceForSystemService" 106 "GetProfileSyncNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForSystemService" 111 "ClearSaveDataThumbnail"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 112 "LoadSaveDataThumbnail"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 113 "GetSaveDataThumbnailExistence"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 120 "ListOpenUsersInApplication"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 130 "ActivateOpenContextRetention"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::account::detail::ISessionObject"))
  (sysmisc-give out-obj0 "nn::account::detail::ISessionObject"))

(defipc-command "nn::account::IAccountServiceForSystemService" 151 "EnsureSignedDeviceIdentifierCacheForNintendoAccountAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountServiceForSystemService" 152 "LoadSignedDeviceIdentifierCacheForNintendoAccount"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 170 "GetNasOp2MembershipStateChangeNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForSystemService" 403 "GetPinCodeParity"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 404 "VerifyPinCode"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 405 "IsPinCodeVerificationForbidden"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 997 "DebugInvalidateTokenCacheForUser"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 998 "DebugSetUserStateClose"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemService" 999 "DebugSetUserStateOpen"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 0 "GetUserCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 1 "GetUserExistence"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 2 "ListAllUsers"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 3 "ListOpenUsers"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 4 "GetLastOpenedUser"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 5 "GetProfile"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::profile::IProfile"))
  (sysmisc-give out-obj0 "nn::account::profile::IProfile"))

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 6 "GetProfileDigest"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 50 "IsUserRegistrationRequestPermitted"
  :args ((pid pid))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 51 "TrySelectUserWithoutInteractionDeprecated"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 52 "TrySelectUserWithoutInteraction"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 99 "DebugActivateOpenContextRetention"
  :out-objects ((out-obj0 "nn::account::detail::ISessionObject"))
  (sysmisc-give out-obj0 "nn::account::detail::ISessionObject"))

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 100 "GetUserRegistrationNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 101 "GetUserStateChangeNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 102 "GetBaasAccountManagerForSystemService"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::baas::IManagerForSystemService"))
  (sysmisc-give out-obj0 "nn::account::baas::IManagerForSystemService"))

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 103 "GetBaasUserAvailabilityChangeNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 104 "GetProfileUpdateNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 105 "CheckNetworkServiceAvailabilityAsync"
  :args ((pid pid))
  :buffers ((buf0 #x19 u8 769))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 106 "GetProfileSyncNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 110 "StoreSaveDataThumbnail"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 111 "ClearSaveDataThumbnail"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 112 "LoadSaveDataThumbnail"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 113 "GetSaveDataThumbnailExistence"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 120 "ListOpenUsersInApplication"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 130 "ActivateOpenContextRetention"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::account::detail::ISessionObject"))
  (sysmisc-give out-obj0 "nn::account::detail::ISessionObject"))

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 140 "ListQualifiedUsers"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 151 "EnsureSignedDeviceIdentifierCacheForNintendoAccountAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 152 "LoadSignedDeviceIdentifierCacheForNintendoAccount"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 170 "GetNasOp2MembershipStateChangeNotifier"
  :out-objects ((out-obj0 "nn::account::detail::INotifier"))
  (sysmisc-give out-obj0 "nn::account::detail::INotifier"))

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 205 "GetProfileEditor"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::profile::IProfileEditor"))
  (sysmisc-give out-obj0 "nn::account::profile::IProfileEditor"))

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 401 "GetPinCodeLength"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 403 "GetPinCodeParity"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 404 "VerifyPinCode"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 405 "IsPinCodeVerificationForbidden"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 997 "DebugInvalidateTokenCacheForUser"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 998 "DebugSetUserStateClose"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IAccountServiceForSystemServiceWithProfileEditor" 999 "DebugSetUserStateOpen"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::IBaasAccessTokenAccessor" 0 "EnsureCacheAsync"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::IBaasAccessTokenAccessor" 1 "LoadCache"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::IBaasAccessTokenAccessor" 2 "GetDeviceAccountId"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::account::baas::IAsyncContextForLoginForOnlinePlay" 0 "GetSystemEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::account::baas::IAsyncContextForLoginForOnlinePlay" 1 "Cancel"
  rc-ok)

(defipc-command "nn::account::baas::IAsyncContextForLoginForOnlinePlay" 2 "HasDone"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::baas::IAsyncContextForLoginForOnlinePlay" 3 "GetResult"
  rc-ok)

(defipc-command "nn::account::baas::IAsyncContextForLoginForOnlinePlay" 100 "GetNetworkServiceLicenseInfoForOnlinePlay"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::baas::IFloatingRegistrationRequest" 0 "GetSessionId"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::baas::IFloatingRegistrationRequest" 12 "GetAccountId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::account::baas::IFloatingRegistrationRequest" 13 "GetLinkedNintendoAccountId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::account::baas::IFloatingRegistrationRequest" 14 "GetNickname"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::baas::IFloatingRegistrationRequest" 15 "GetProfileImage"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::baas::IFloatingRegistrationRequest" 21 "LoadIdTokenCache"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::baas::IFloatingRegistrationRequest" 100 "RegisterUser"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::baas::IFloatingRegistrationRequest" 101 "RegisterUserWithUid"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::account::baas::IFloatingRegistrationRequest" 102 "RegisterNetworkServiceAccountAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::baas::IFloatingRegistrationRequest" 103 "RegisterNetworkServiceAccountWithUidAsync"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::baas::IFloatingRegistrationRequest" 110 "SetSystemProgramIdentification"
  :args ((pid pid))
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::account::baas::IFloatingRegistrationRequest" 111 "EnsureIdTokenCacheAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::baas::IGuestLoginRequest" 0 "GetSessionId"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::baas::IGuestLoginRequest" 12 "GetAccountId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::account::baas::IGuestLoginRequest" 13 "GetLinkedNintendoAccountId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::account::baas::IGuestLoginRequest" 14 "GetNickname"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::baas::IGuestLoginRequest" 15 "GetProfileImage"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::baas::IGuestLoginRequest" 16 "GetProfileLargeImage"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::baas::IGuestLoginRequest" 21 "LoadIdTokenCache"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::baas::IManagerForApplication" 150 "CreateAuthorizationRequest"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x19 u8 769))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::account::nas::IAuthorizationRequest"))
  (sysmisc-give out-obj0 "nn::account::nas::IAuthorizationRequest"))

(defipc-command "nn::account::baas::IManagerForApplication" 170 "LoadNetworkServiceLicenseKindAsync"
  :out-objects ((out-obj0 "nn::account::baas::IAsyncContextForLoginForOnlinePlay"))
  (sysmisc-give out-obj0 "nn::account::baas::IAsyncContextForLoginForOnlinePlay"))

(defipc-command "nn::account::detail::INotifier" 0 "GetSystemEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::account::detail::ISessionObject" 999 "Dummy"
  rc-ok)

(defipc-command "nn::account::detail::IUserStateManager" 100 "EnableQualificationLimitation"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::account::detail::IUserStateManager" 101 "DisableQualificationLimitation"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::account::detail::IUserStateManager" 110 "SelectQualifiedUsers"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xa) (buf1 #x9))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::detail::IUserStateManager" 900 "SetUserUnqualifiedForDebug"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::detail::IUserStateManager" 901 "UnsetUserUnqualifiedForDebug"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::account::detail::IUserStateManager" 902 "ListUsersUnqualifiedForDebug"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::http::IOAuthProcedure" 0 "PrepareAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::http::IOAuthProcedure" 1 "GetRequest"
  :buffers ((buf0 #x1a) (buf1 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::account::http::IOAuthProcedure" 2 "ApplyResponse"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::account::http::IOAuthProcedure" 3 "ApplyResponseAsync"
  :buffers ((buf0 #x9))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::http::IOAuthProcedure" 10 "Suspend"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::nas::IAuthorizationRequest" 0 "GetSessionId"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::nas::IAuthorizationRequest" 10 "InvokeWithoutInteractionAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::nas::IAuthorizationRequest" 19 "IsAuthorized"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::nas::IAuthorizationRequest" 20 "GetAuthorizationCode"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::nas::IAuthorizationRequest" 21 "GetIdToken"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::nas::IAuthorizationRequest" 22 "GetState"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForExternalNsa" 0 "PrepareAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::nas::IOAuthProcedureForExternalNsa" 1 "GetRequest"
  :buffers ((buf0 #x1a) (buf1 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForExternalNsa" 2 "ApplyResponse"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForExternalNsa" 3 "ApplyResponseAsync"
  :buffers ((buf0 #x9))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::nas::IOAuthProcedureForExternalNsa" 10 "Suspend"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForExternalNsa" 100 "GetAccountId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForExternalNsa" 101 "GetLinkedNintendoAccountId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForExternalNsa" 102 "GetNickname"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForExternalNsa" 103 "GetProfileImage"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForExternalNsa" 104 "GetProfileLargeImage"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForExternalNsa" 1000 "GetRequestForMoving"
  :buffers ((buf0 #x1a) (buf1 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForNintendoAccountLinkage" 0 "PrepareAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::nas::IOAuthProcedureForNintendoAccountLinkage" 1 "GetRequest"
  :buffers ((buf0 #x1a) (buf1 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForNintendoAccountLinkage" 2 "ApplyResponse"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForNintendoAccountLinkage" 3 "ApplyResponseAsync"
  :buffers ((buf0 #x9))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::nas::IOAuthProcedureForNintendoAccountLinkage" 10 "Suspend"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForNintendoAccountLinkage" 100 "GetRequestWithTheme"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x1a) (buf1 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForNintendoAccountLinkage" 101 "IsNetworkServiceAccountReplaced"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForNintendoAccountLinkage" 200 "ApplyAsyncWithAuthorizedToken"
  :buffers ((buf0 #x9) (buf1 #x9) (buf2 #x9))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 0 "PrepareAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 1 "GetRequest"
  :buffers ((buf0 #x1a) (buf1 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 2 "ApplyResponse"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 3 "ApplyResponseAsync"
  :buffers ((buf0 #x9))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 10 "Suspend"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 100 "GetAccountId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 101 "GetLinkedNintendoAccountId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 102 "GetNickname"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 103 "GetProfileImage"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 104 "GetProfileLargeImage"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 110 "RegisterUserAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 111 "GetUid"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 200 "ApplyResponseForUserCreationAsync"
  :buffers ((buf0 #x9))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 205 "SuspendAfterApplyResponse"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 210 "IsProfileAvailable"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 220 "RegisterUserAsyncWithoutProfile"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 221 "RegisterUserWithProfileAsync"
  :args ((in-raw (bytes #x21 1)))
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::nas::IOAuthProcedureForUserRegistration" 230 "RegisterUserWithLargeImageProfileAsync"
  :args ((in-raw (bytes #x21 1)))
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::account::profile::IProfile" 40 "GetStableUserId"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::profile::IProfileEditor" 40 "GetStableUserId"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::account::profile::IProfileEditor" 110 "StoreWithLargeImage"
  :args ((in-raw (bytes #x38 8)))
  :buffers ((buf0 #x19 u8 769) (buf1 #x5))
  rc-ok)

;;; ---- am (325 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 100 "OpenSystemAppletProxyOld"
  :args ((pid pid))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::am::service::ISystemAppletProxy"))
  (sysmisc-give out-obj0 "nn::am::service::ISystemAppletProxy"))

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 110 "OpenSystemAppletProxy"
  :args ((pid pid))
  :buffers ((buf0 #x15))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::am::service::ISystemAppletProxy"))
  (sysmisc-give out-obj0 "nn::am::service::ISystemAppletProxy"))

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 200 "OpenLibraryAppletProxyOld"
  :args ((pid pid))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::am::service::ILibraryAppletProxy"))
  (sysmisc-give out-obj0 "nn::am::service::ILibraryAppletProxy"))

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 201 "OpenLibraryAppletProxy"
  :args ((pid pid))
  :buffers ((buf0 #x15))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::am::service::ILibraryAppletProxy"))
  (sysmisc-give out-obj0 "nn::am::service::ILibraryAppletProxy"))

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 300 "OpenOverlayAppletProxy"
  :args ((pid pid))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::am::service::IOverlayAppletProxy"))
  (sysmisc-give out-obj0 "nn::am::service::IOverlayAppletProxy"))

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 400 "CreateSelfLibraryAppletCreatorForDevelop"
  :args ((pid pid))
  :out-objects ((out-obj0 "nn::am::service::ILibraryAppletCreator"))
  (sysmisc-give out-obj0 "nn::am::service::ILibraryAppletCreator"))

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 410 "GetSystemAppletControllerForDebug"
  :out-objects ((out-obj0 "nn::am::service::ISystemAppletControllerForDebug"))
  (sysmisc-give out-obj0 "nn::am::service::ISystemAppletControllerForDebug"))

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 450 "GetSystemProcessCommonFunctions"
  :out-objects ((out-obj0 "nn::am::service::ISystemProcessCommonFunctions"))
  (sysmisc-give out-obj0 "nn::am::service::ISystemProcessCommonFunctions"))

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 460 "Cmd460"
  :out-objects ((out-obj0 "nn::am::service::IAppletAlternativeFunctions"))
  (sysmisc-give out-obj0 "nn::am::service::IAppletAlternativeFunctions"))

(defipc-command "nn::am::service::IAllSystemAppletProxiesService" 1000 "GetDebugFunctions"
  :out-objects ((out-obj0 "nn::am::service::IDebugFunctions"))
  (sysmisc-give out-obj0 "nn::am::service::IDebugFunctions"))

(defipc-command "nn::am::service::IApmManager" 0 "OpenSession"
  :out-objects ((out-obj0 "nn::am::service::IApmSession"))
  (sysmisc-give out-obj0 "nn::am::service::IApmSession"))

(defipc-command "nn::am::service::IApmManager" 1 "GetPerformanceMode"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::IApmManager" 6 "IsCpuOverclockEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IApmSession" 0 "SetPerformanceConfiguration"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::IApmSession" 1 "GetPerformanceConfiguration"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::IApmSession" 2 "SetCpuOverclockEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IAppletAccessor" 0 "GetAppletStateChangedEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::am::service::IAppletAccessor" 1 "IsCompleted"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IAppletAccessor" 10 "Start"
  rc-ok)

(defipc-command "nn::am::service::IAppletAccessor" 20 "RequestExit"
  rc-ok)

(defipc-command "nn::am::service::IAppletAccessor" 25 "Terminate"
  rc-ok)

(defipc-command "nn::am::service::IAppletAccessor" 30 "GetResult"
  rc-ok)

(defipc-command "nn::am::service::IAppletAlternativeFunctions" 0 "Cmd0"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::IAppletAlternativeFunctions" 1 "Cmd1"
  :args ((in-raw (bytes #xc 4)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::IAppletAlternativeFunctions" 2 "Cmd2"
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 0 "SetTerminateResult"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 10 "ReadThemeStorage"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 11 "WriteThemeStorage"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 20 "PushToAppletBoundChannel"
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 21 "TryPopFromAppletBoundChannel"
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  (sysmisc-give out-obj0 "nn::am::service::IStorage"))

(defipc-command "nn::am::service::IAppletCommonFunctions" 40 "GetDisplayLogicalResolution"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 42 "SetDisplayMagnification"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 50 "SetHomeButtonDoubleClickEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-1* (wr8 in-raw)) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 51 "GetHomeButtonDoubleClickEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-1*) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 52 "IsHomeButtonShortPressedBlocked"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 60 "IsVrModeCurtainRequired"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 61 "IsSleepRequiredByHighTemperature"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 62 "IsSleepRequiredByLowBattery"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 70 "SetCpuBoostRequestPriority"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 80 "SetHandlingCaptureButtonShortPressedMessageEnabledForApplet"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 81 "SetHandlingCaptureButtonLongPressedMessageEnabledForApplet"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 82 "SetBlockingCaptureButtonInEntireSystem"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 90 "OpenNamedChannelAsParent"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::am::service::IStorageChannel"))
  (sysmisc-give out-obj0 "nn::am::service::IStorageChannel"))

(defipc-command "nn::am::service::IAppletCommonFunctions" 91 "OpenNamedChannelAsChild"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::am::service::IStorageChannel"))
  (sysmisc-give out-obj0 "nn::am::service::IStorageChannel"))

(defipc-command "nn::am::service::IAppletCommonFunctions" 100 "SetApplicationCoreUsageMode"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 160 "GetNotificationReceiverService"
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::am::service::IAppletCommonFunctions" 161 "GetNotificationSenderService"
  :out-objects ((out-obj0 "nn::am::service::ISenderService"))
  (sysmisc-give out-obj0 "nn::am::service::ISenderService"))

(defipc-command "nn::am::service::IAppletCommonFunctions" 300 "GetCurrentApplicationId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 310 "IsSystemAppletHomeMenu"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 311 "Cmd311"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 320 "SetGpuTimeSliceBoost"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 321 "SetGpuTimeSliceBoostDueToApplication"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 322 "Cmd322"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 330 "Cmd330"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 340 "Cmd340"
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 341 "Cmd341"
  rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 342 "Cmd342"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 350 "Cmd350"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::am::service::IAppletCommonFunctions" 360 "Cmd360"
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 0 "GetAppletStateChangedEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::am::service::IApplicationAccessor" 1 "IsCompleted"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 10 "Start"
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 20 "RequestExit"
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 25 "Terminate"
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 30 "GetResult"
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 101 "RequestForApplicationToGetForeground"
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 110 "TerminateAllLibraryApplets"
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 111 "AreAnyLibraryAppletsLeft"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 112 "GetCurrentLibraryApplet"
  :out-objects ((out-obj0 "nn::am::service::IAppletAccessor"))
  (sysmisc-give out-obj0 "nn::am::service::IAppletAccessor"))

(defipc-command "nn::am::service::IApplicationAccessor" 120 "GetApplicationId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 121 "PushLaunchParameter"
  :args ((in-raw (bytes #x4 4)))
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 122 "GetApplicationControlProperty"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 123 "GetApplicationLaunchProperty"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 124 "GetApplicationLaunchRequestInfo"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 130 "SetUsers"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 131 "CheckRightsEnvironmentAvailable"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 132 "GetNsRightsEnvironmentHandle"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 140 "GetDesirableUids"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 150 "ReportApplicationExitTimeout"
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 160 "SetApplicationAttribute"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 170 "HasSaveDataAccessPermission"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 180 "PushToFriendInvitationStorageChannel"
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 190 "PushToNotificationStorageChannel"
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 200 "RequestApplicationSoftReset"
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 201 "RestartApplicationTimer"
  rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 300 "Cmd300"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IApplicationAccessor" 301 "Cmd301"
  :outs ((out-raw (bytes #x20 8)))
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  (sysh-zero-out out-raw 32) (sysmisc-give out-obj0 "nn::am::service::IStorage"))

(defipc-command "nn::am::service::IApplicationAccessor" 310 "Cmd310"
  rc-ok)

(defipc-command "nn::am::service::IApplicationCreator" 0 "CreateApplication"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::am::service::IApplicationAccessor"))
  (sysmisc-give out-obj0 "nn::am::service::IApplicationAccessor"))

(defipc-command "nn::am::service::IApplicationCreator" 1 "PopLaunchRequestedApplication"
  :out-objects ((out-obj0 "nn::am::service::IApplicationAccessor"))
  (sysmisc-give out-obj0 "nn::am::service::IApplicationAccessor"))

(defipc-command "nn::am::service::IApplicationCreator" 10 "CreateSystemApplication"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::am::service::IApplicationAccessor"))
  (sysmisc-give out-obj0 "nn::am::service::IApplicationAccessor"))

(defipc-command "nn::am::service::IApplicationCreator" 100 "PopFloatingApplicationForDevelopment"
  :out-objects ((out-obj0 "nn::am::service::IApplicationAccessor"))
  (sysmisc-give out-obj0 "nn::am::service::IApplicationAccessor"))

(defipc-command "nn::am::service::IApplicationFunctions" 10 "CreateApplicationAndPushAndRequestToStart"
  :args ((in-raw (bytes #x8 8)))
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 11 "CreateApplicationAndPushAndRequestToStartForQuest"
  :args ((in-raw (bytes #x10 8)))
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 12 "CreateApplicationAndRequestToStart"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 13 "CreateApplicationAndRequestToStartForQuest"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 14 "CreateApplicationWithAttributeAndPushAndRequestToStartForQuest"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 15 "CreateApplicationWithAttributeAndRequestToStartForQuest"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 24 "GetLaunchStorageInfoForDebug"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 72 "RequestToSleep"
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 112 "Cmd112"
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 113 "Cmd113"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 180 "GetLaunchRequiredVersion"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x40 8)))
  (sysh-zero-out out-raw 64) rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 181 "UpgradeLaunchRequiredVersion"
  :args ((pid pid) (in-raw (bytes #x48 8)))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 190 "SendServerMaintenanceOverlayNotification"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 220 "SetAudioOutputPolicy"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 300 "CreateMovieWriter"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::am::service::IMovieWriter"))
  (sysmisc-give out-obj0 "nn::am::service::IMovieWriter"))

(defipc-command "nn::am::service::IApplicationFunctions" 310 "RequestExitApplicationAndTryPopMessage"
  :args ((in-raw (bytes #x18 8)))
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::IApplicationFunctions" 500 "StartContinuousRecordingFlushForDebug"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::am::service::IApplicationFunctions" 1001 "PrepareForJit"
  rc-ok)

(defipc-command "nn::am::service::IApplicationObserver" 1 "Cmd1"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::am::service::IApplicationObserver" 2 "Cmd2"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::IApplicationObserver" 10 "Cmd10"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::am::service::IApplicationObserver" 20 "Cmd20"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::IApplicationObserver" 30 "Cmd30"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::IAudioController" 5 "Cmd5"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 15 "Cmd15"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::am::service::ICommonStateGetter" 40 "GetCradleFwVersion"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 64 "SetTvPowerStateMatchingMode"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 65 "GetApplicationIdByContentActionName"
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 80 "PerformSystemButtonPressingIfInFocus"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 120 "GetAppletLaunchedHistory"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 400 "ActivateMigrationService"
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 401 "DeactivateMigrationService"
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 500 "DisableSleepTillShutdown"
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 501 "SuppressDisablingSleepTemporarily"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 600 "SetHidInputMagnificationForApplication"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 610 "Cmd610"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 611 "Cmd611"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 910 "GetLaunchRequiredTick"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 1003 "GetVrLaboGoggleViewport"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 1004 "GetPanelPhysicalSizeForSpecificTitle"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::ICommonStateGetter" 1005 "GetPanelResolutionForSpecificTitle"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::ICradleFirmwareUpdater" 0 "StartUpdate"
  rc-ok)

(defipc-command "nn::am::service::ICradleFirmwareUpdater" 1 "FinishUpdate"
  rc-ok)

(defipc-command "nn::am::service::ICradleFirmwareUpdater" 2 "GetUpdateDeviceStatus"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::am::service::ICradleFirmwareUpdater" 3 "GetUpdateProgress"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::am::service::ICradleFirmwareUpdater" 4 "GetUpdateProgressInfo"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::am::service::ICradleFirmwareUpdater" 5 "GetUpdateProgress2"
  rc-ok)

(defipc-command "nn::am::service::IGlobalStateController" 0 "RequestToEnterSleep"
  rc-ok)

(defipc-command "nn::am::service::IGlobalStateController" 1 "EnterSleep"
  rc-ok)

(defipc-command "nn::am::service::IGlobalStateController" 2 "StartSleepSequence"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IGlobalStateController" 3 "StartShutdownSequence"
  rc-ok)

(defipc-command "nn::am::service::IGlobalStateController" 4 "StartRebootSequence"
  rc-ok)

(defipc-command "nn::am::service::IGlobalStateController" 9 "IsAutoPowerDownRequested"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IGlobalStateController" 10 "LoadAndApplyIdlePolicySettings"
  rc-ok)

(defipc-command "nn::am::service::IGlobalStateController" 11 "NotifyCecSettingsChanged"
  rc-ok)

(defipc-command "nn::am::service::IGlobalStateController" 12 "SetDefaultHomeButtonLongPressTime"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::IGlobalStateController" 13 "UpdateDefaultDisplayResolution"
  rc-ok)

(defipc-command "nn::am::service::IGlobalStateController" 14 "ShouldSleepOnBoot"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IGlobalStateController" 15 "GetHdcpAuthenticationFailedEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::am::service::IGlobalStateController" 30 "OpenCradleFirmwareUpdater"
  :out-objects ((out-obj0 "nn::am::service::ICradleFirmwareUpdater"))
  (sysmisc-give out-obj0 "nn::am::service::ICradleFirmwareUpdater"))

(defipc-command "nn::am::service::IHomeMenuFunctions" 10 "RequestToGetForeground"
  rc-ok)

(defipc-command "nn::am::service::IHomeMenuFunctions" 11 "LockForeground"
  rc-ok)

(defipc-command "nn::am::service::IHomeMenuFunctions" 12 "UnlockForeground"
  rc-ok)

(defipc-command "nn::am::service::IHomeMenuFunctions" 20 "PopFromGeneralChannel"
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  (sysmisc-give out-obj0 "nn::am::service::IStorage"))

(defipc-command "nn::am::service::IHomeMenuFunctions" 21 "GetPopFromGeneralChannelEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::am::service::IHomeMenuFunctions" 30 "GetHomeButtonWriterLockAccessor"
  :out-objects ((out-obj0 "nn::am::service::ILockAccessor"))
  (sysmisc-give out-obj0 "nn::am::service::ILockAccessor"))

(defipc-command "nn::am::service::IHomeMenuFunctions" 31 "GetWriterLockAccessorEx"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::am::service::ILockAccessor"))
  (sysmisc-give out-obj0 "nn::am::service::ILockAccessor"))

(defipc-command "nn::am::service::IHomeMenuFunctions" 40 "IsSleepEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IHomeMenuFunctions" 41 "IsRebootEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IHomeMenuFunctions" 50 "LaunchSystemApplet"
  rc-ok)

(defipc-command "nn::am::service::IHomeMenuFunctions" 51 "LaunchStarter"
  rc-ok)

(defipc-command "nn::am::service::IHomeMenuFunctions" 60 "Cmd60"
  rc-ok)

(defipc-command "nn::am::service::IHomeMenuFunctions" 61 "Cmd61"
  rc-ok)

(defipc-command "nn::am::service::IHomeMenuFunctions" 100 "PopRequestLaunchApplicationForDebug"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::am::service::IHomeMenuFunctions" 110 "IsForceTerminateApplicationDisabledForDebug"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IHomeMenuFunctions" 200 "LaunchDevMenu"
  rc-ok)

(defipc-command "nn::am::service::IHomeMenuFunctions" 1000 "SetLastApplicationExitReason"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletAccessor" 80 "RequestForLibraryAppletToGetForeground"
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletAccessor" 81 "GetCurrentChildLibraryApplet"
  :out-objects ((out-obj0 "nn::am::service::IAppletAccessor"))
  (sysmisc-give out-obj0 "nn::am::service::IAppletAccessor"))

(defipc-command "nn::am::service::ILibraryAppletAccessor" 102 "PushExtraStorage"
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletProxy" 0 "GetCommonStateGetter"
  :out-objects ((out-obj0 "nn::am::service::ICommonStateGetter"))
  (sysmisc-give out-obj0 "nn::am::service::ICommonStateGetter"))

(defipc-command "nn::am::service::ILibraryAppletProxy" 1 "GetSelfController"
  :out-objects ((out-obj0 "nn::am::service::ISelfController"))
  (sysmisc-give out-obj0 "nn::am::service::ISelfController"))

(defipc-command "nn::am::service::ILibraryAppletProxy" 2 "GetWindowController"
  :out-objects ((out-obj0 "nn::am::service::IWindowController"))
  (sysmisc-give out-obj0 "nn::am::service::IWindowController"))

(defipc-command "nn::am::service::ILibraryAppletProxy" 3 "GetAudioController"
  :out-objects ((out-obj0 "nn::am::service::IAudioController"))
  (sysmisc-give out-obj0 "nn::am::service::IAudioController"))

(defipc-command "nn::am::service::ILibraryAppletProxy" 4 "GetDisplayController"
  :out-objects ((out-obj0 "nn::am::service::IDisplayController"))
  (sysmisc-give out-obj0 "nn::am::service::IDisplayController"))

(defipc-command "nn::am::service::ILibraryAppletProxy" 10 "GetProcessWindingController"
  :out-objects ((out-obj0 "nn::am::service::IProcessWindingController"))
  (sysmisc-give out-obj0 "nn::am::service::IProcessWindingController"))

(defipc-command "nn::am::service::ILibraryAppletProxy" 11 "GetLibraryAppletCreator"
  :out-objects ((out-obj0 "nn::am::service::ILibraryAppletCreator"))
  (sysmisc-give out-obj0 "nn::am::service::ILibraryAppletCreator"))

(defipc-command "nn::am::service::ILibraryAppletProxy" 20 "OpenLibraryAppletSelfAccessor"
  :out-objects ((out-obj0 "nn::am::service::ILibraryAppletSelfAccessor"))
  (sysmisc-give out-obj0 "nn::am::service::ILibraryAppletSelfAccessor"))

(defipc-command "nn::am::service::ILibraryAppletProxy" 21 "GetAppletCommonFunctions"
  :out-objects ((out-obj0 "nn::am::service::IAppletCommonFunctions"))
  (sysmisc-give out-obj0 "nn::am::service::IAppletCommonFunctions"))

(defipc-command "nn::am::service::ILibraryAppletProxy" 22 "GetHomeMenuFunctions"
  :out-objects ((out-obj0 "nn::am::service::IHomeMenuFunctions"))
  (sysmisc-give out-obj0 "nn::am::service::IHomeMenuFunctions"))

(defipc-command "nn::am::service::ILibraryAppletProxy" 23 "GetGlobalStateController"
  :out-objects ((out-obj0 "nn::am::service::IGlobalStateController"))
  (sysmisc-give out-obj0 "nn::am::service::IGlobalStateController"))

(defipc-command "nn::am::service::ILibraryAppletProxy" 1000 "GetDebugFunctions"
  :out-objects ((out-obj0 "nn::am::service::IDebugFunctions"))
  (sysmisc-give out-obj0 "nn::am::service::IDebugFunctions"))

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 0 "PopInData"
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  (sysmisc-give out-obj0 "nn::am::service::IStorage"))

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 1 "PushOutData"
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 2 "PopInteractiveInData"
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  (sysmisc-give out-obj0 "nn::am::service::IStorage"))

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 3 "PushInteractiveOutData"
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 5 "GetPopInDataEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 6 "GetPopInteractiveInDataEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 10 "ExitProcessAndReturn"
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 11 "GetLibraryAppletInfo"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 12 "GetMainAppletIdentityInfo"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 13 "CanUseApplicationCore"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 14 "GetCallerAppletIdentityInfo"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 15 "GetMainAppletApplicationControlProperty"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 16 "GetMainAppletStorageId"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 17 "GetCallerAppletIdentityInfoStack"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 18 "GetNextReturnDestinationAppletIdentityInfo"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 19 "GetDesirableKeyboardLayout"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 20 "PopExtraStorage"
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  (sysmisc-give out-obj0 "nn::am::service::IStorage"))

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 25 "GetPopExtraStorageEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 30 "UnpopInData"
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 31 "UnpopExtraStorage"
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 40 "GetIndirectLayerProducerHandle"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 50 "ReportVisibleError"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 51 "ReportVisibleErrorWithErrorContext"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 60 "GetMainAppletApplicationDesiredLanguage"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 70 "GetCurrentApplicationId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 80 "RequestExitToSelf"
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 90 "CreateApplicationAndPushAndRequestToLaunch"
  :args ((in-raw (bytes #x8 8)))
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 100 "CreateGameMovieTrimmer"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::grcsrv::IGameMovieTrimmer"))
  (sysmisc-give out-obj0 "nn::grcsrv::IGameMovieTrimmer"))

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 101 "ReserveResourceForMovieOperation"
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 102 "UnreserveResourceForMovieOperation"
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 110 "GetMainAppletAvailableUsers"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 120 "GetLaunchStorageInfoForDebug"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 130 "GetGpuErrorDetectedSystemEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 140 "SetApplicationMemoryReservation"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 150 "ShouldSetGpuTimeSliceManually"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::ILibraryAppletSelfAccessor" 160 "GetLibraryAppletInfoEx"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::IMovieWriter" 0 "CreateAmInterface"
  :out-objects ((out-obj0 "nn::grcsrv::IMovieWriter"))
  (sysmisc-give out-obj0 "nn::grcsrv::IMovieWriter"))

(defipc-command "nn::am::service::INotificationReceiver" 0 "AddSource"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::am::service::INotificationReceiver" 1 "RemoveSource"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::am::service::INotificationReceiver" 2 "GetEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::am::service::INotificationReceiver" 3 "Receive"
  :outs ((out-raw (bytes #x80 8)))
  (sysh-zero-out out-raw 128) rc-ok)

(defipc-command "nn::am::service::INotificationReceiver" 4 "ReceiveWithTick"
  :outs ((out-raw (bytes #x88 8)))
  (sysh-zero-out out-raw 136) rc-ok)

(defipc-command "nn::am::service::INotificationSender" 0 "Send"
  :args ((in-raw (bytes #x88 8)))
  rc-ok)

(defipc-command "nn::am::service::INotificationSender" 1 "GetUnreceivedMessageCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2000 "GetGraphicsInterfaceForNxCompat"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2001 "Cmd2001"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2002 "Cmd2002"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2003 "SetCopyright"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2004 "Cmd2004"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2010 "Cmd2010"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2020 "Initialize"
  rc-ok)

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2030 "GetVsyncEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2040 "GetVsyncTimestamp"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2050 "Cmd2050"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2060 "Cmd2060"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::INxCompatApplicationFunctions" 2070 "CreateMovieMaker"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::am::service::IMovieMaker"))
  (sysmisc-give out-obj0 "nn::am::service::IMovieMaker"))

(defipc-command "nn::am::service::IOverlayAppletProxy" 0 "GetCommonStateGetter"
  :out-objects ((out-obj0 "nn::am::service::ICommonStateGetter"))
  (sysmisc-give out-obj0 "nn::am::service::ICommonStateGetter"))

(defipc-command "nn::am::service::IOverlayAppletProxy" 1 "GetSelfController"
  :out-objects ((out-obj0 "nn::am::service::ISelfController"))
  (sysmisc-give out-obj0 "nn::am::service::ISelfController"))

(defipc-command "nn::am::service::IOverlayAppletProxy" 2 "GetWindowController"
  :out-objects ((out-obj0 "nn::am::service::IWindowController"))
  (sysmisc-give out-obj0 "nn::am::service::IWindowController"))

(defipc-command "nn::am::service::IOverlayAppletProxy" 3 "GetAudioController"
  :out-objects ((out-obj0 "nn::am::service::IAudioController"))
  (sysmisc-give out-obj0 "nn::am::service::IAudioController"))

(defipc-command "nn::am::service::IOverlayAppletProxy" 4 "GetDisplayController"
  :out-objects ((out-obj0 "nn::am::service::IDisplayController"))
  (sysmisc-give out-obj0 "nn::am::service::IDisplayController"))

(defipc-command "nn::am::service::IOverlayAppletProxy" 10 "GetProcessWindingController"
  :out-objects ((out-obj0 "nn::am::service::IProcessWindingController"))
  (sysmisc-give out-obj0 "nn::am::service::IProcessWindingController"))

(defipc-command "nn::am::service::IOverlayAppletProxy" 11 "GetLibraryAppletCreator"
  :out-objects ((out-obj0 "nn::am::service::ILibraryAppletCreator"))
  (sysmisc-give out-obj0 "nn::am::service::ILibraryAppletCreator"))

(defipc-command "nn::am::service::IOverlayAppletProxy" 20 "GetOverlayFunctions"
  :out-objects ((out-obj0 "nn::am::service::IOverlayFunctions"))
  (sysmisc-give out-obj0 "nn::am::service::IOverlayFunctions"))

(defipc-command "nn::am::service::IOverlayAppletProxy" 21 "GetAppletCommonFunctions"
  :out-objects ((out-obj0 "nn::am::service::IAppletCommonFunctions"))
  (sysmisc-give out-obj0 "nn::am::service::IAppletCommonFunctions"))

(defipc-command "nn::am::service::IOverlayAppletProxy" 23 "GetGlobalStateController"
  :out-objects ((out-obj0 "nn::am::service::IGlobalStateController"))
  (sysmisc-give out-obj0 "nn::am::service::IGlobalStateController"))

(defipc-command "nn::am::service::IOverlayAppletProxy" 1000 "GetDebugFunctions"
  :out-objects ((out-obj0 "nn::am::service::IDebugFunctions"))
  (sysmisc-give out-obj0 "nn::am::service::IDebugFunctions"))

(defipc-command "nn::am::service::IOverlayFunctions" 0 "BeginToWatchShortHomeButtonMessage"
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 1 "EndToWatchShortHomeButtonMessage"
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 2 "GetApplicationIdForLogo"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 3 "SetGpuTimeSliceBoost"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 4 "SetAutoSleepTimeAndDimmingTimeEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 5 "TerminateApplicationAndSetReason"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 6 "SetScreenShotPermissionGlobally"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 10 "StartShutdownSequenceForOverlay"
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 11 "StartRebootSequenceForOverlay"
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 20 "SetHandlingHomeButtonShortPressedEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 21 "SetHandlingTouchScreenInputEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 30 "SetHealthWarningShowingState"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 31 "IsHealthWarningRequired"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 40 "GetApplicationNintendoLogo"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 41 "GetApplicationStartupMovie"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 50 "SetGpuTimeSliceBoostForApplication"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 60 "Cmd60"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 70 "Cmd70"
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 71 "Cmd71"
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 75 "Cmd75"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 90 "SetRequiresGpuResourceUse"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::IOverlayFunctions" 101 "BeginToObserveHidInputForDevelop"
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 15 "SetScreenShotAppletIdentityInfo"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 17 "SetControllerFirmwareUpdateSection"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 18 "SetRequiresCaptureButtonShortPressedMessage"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 20 "SetDesirableKeyboardLayout"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 21 "GetScreenShotProgramId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::ISelfController" 22 "GetScreenShotAcdIndex"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::ISelfController" 23 "GetScreenShotApparentPlatform"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::am::service::ISelfController" 24 "GetScreenShotApplicationProperty"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::am::service::ISelfController" 42 "GetSystemSharedLayerHandle"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::am::service::ISelfController" 43 "GetSystemSharedBufferHandle"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::ISelfController" 45 "SetManagedDisplayLayerSeparationMode"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 46 "SetRecordingLayerCompositionEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 50 "SetHandlesRequestToDisplay"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 51 "ApproveToDisplay"
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 60 "OverrideAutoSleepTimeAndDimmingTime"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 64 "SetInputDetectionSourceSet"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 70 "ReportMultimediaError"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 71 "GetCurrentIlluminanceEx"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::am::service::ISelfController" 72 "SetInputDetectionPolicy"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 73 "Cmd73"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 80 "SetWirelessPriorityMode"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 200 "Cmd200"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 210 "Cmd210"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 211 "Cmd211"
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 220 "Cmd220"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 221 "Cmd221"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::am::service::ISelfController" 230 "Cmd230"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::am::service::ISelfController" 1000 "GetDebugStorageChannel"
  :out-objects ((out-obj0 "nn::am::service::IStorageChannel"))
  (sysmisc-give out-obj0 "nn::am::service::IStorageChannel"))

(defipc-command "nn::am::service::ISelfController" 2402 "Cmd2402"
  :args ((in-raw (bytes #x2 2)))
  rc-ok)

(defipc-command "nn::am::service::ISenderService" 0 "OpenSender"
  :args ((in-raw (bytes #x18 8)))
  :out-objects ((out-obj0 "nn::am::service::INotificationSender"))
  (sysmisc-give out-obj0 "nn::am::service::INotificationSender"))

(defipc-command "nn::am::service::IStorageChannel" 0 "Push"
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::IStorageChannel" 1 "Unpop"
  :objects ((obj0 "xspe::stub::IObject"))
  rc-ok)

(defipc-command "nn::am::service::IStorageChannel" 2 "Pop"
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  (sysmisc-give out-obj0 "nn::am::service::IStorage"))

(defipc-command "nn::am::service::IStorageChannel" 3 "GetPopEventHandle"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::am::service::IStorageChannel" 4 "Clear"
  rc-ok)

(defipc-command "nn::am::service::ISystemAppletControllerForDebug" 1 "RequestLaunchApplicationForDebug"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::am::service::ISystemAppletControllerForDebug" 2 "GetDebugStorageChannel"
  :out-objects ((out-obj0 "nn::am::service::IStorageChannel"))
  (sysmisc-give out-obj0 "nn::am::service::IStorageChannel"))

(defipc-command "nn::am::service::ISystemAppletControllerForDebug" 3 "CreateStorageForDebug"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::am::service::IStorage"))
  (sysmisc-give out-obj0 "nn::am::service::IStorage"))

(defipc-command "nn::am::service::ISystemAppletControllerForDebug" 4 "CreateCradleFirmwareUpdaterForDebug"
  :out-objects ((out-obj0 "nn::am::service::ICradleFirmwareUpdater"))
  (sysmisc-give out-obj0 "nn::am::service::ICradleFirmwareUpdater"))

(defipc-command "nn::am::service::ISystemAppletProxy" 0 "GetCommonStateGetter"
  :out-objects ((out-obj0 "nn::am::service::ICommonStateGetter"))
  (sysmisc-give out-obj0 "nn::am::service::ICommonStateGetter"))

(defipc-command "nn::am::service::ISystemAppletProxy" 1 "GetSelfController"
  :out-objects ((out-obj0 "nn::am::service::ISelfController"))
  (sysmisc-give out-obj0 "nn::am::service::ISelfController"))

(defipc-command "nn::am::service::ISystemAppletProxy" 2 "GetWindowController"
  :out-objects ((out-obj0 "nn::am::service::IWindowController"))
  (sysmisc-give out-obj0 "nn::am::service::IWindowController"))

(defipc-command "nn::am::service::ISystemAppletProxy" 3 "GetAudioController"
  :out-objects ((out-obj0 "nn::am::service::IAudioController"))
  (sysmisc-give out-obj0 "nn::am::service::IAudioController"))

(defipc-command "nn::am::service::ISystemAppletProxy" 4 "GetDisplayController"
  :out-objects ((out-obj0 "nn::am::service::IDisplayController"))
  (sysmisc-give out-obj0 "nn::am::service::IDisplayController"))

(defipc-command "nn::am::service::ISystemAppletProxy" 10 "GetProcessWindingController"
  :out-objects ((out-obj0 "nn::am::service::IProcessWindingController"))
  (sysmisc-give out-obj0 "nn::am::service::IProcessWindingController"))

(defipc-command "nn::am::service::ISystemAppletProxy" 11 "GetLibraryAppletCreator"
  :out-objects ((out-obj0 "nn::am::service::ILibraryAppletCreator"))
  (sysmisc-give out-obj0 "nn::am::service::ILibraryAppletCreator"))

(defipc-command "nn::am::service::ISystemAppletProxy" 20 "GetHomeMenuFunctions"
  :out-objects ((out-obj0 "nn::am::service::IHomeMenuFunctions"))
  (sysmisc-give out-obj0 "nn::am::service::IHomeMenuFunctions"))

(defipc-command "nn::am::service::ISystemAppletProxy" 21 "GetGlobalStateController"
  :out-objects ((out-obj0 "nn::am::service::IGlobalStateController"))
  (sysmisc-give out-obj0 "nn::am::service::IGlobalStateController"))

(defipc-command "nn::am::service::ISystemAppletProxy" 22 "GetApplicationCreator"
  :out-objects ((out-obj0 "nn::am::service::IApplicationCreator"))
  (sysmisc-give out-obj0 "nn::am::service::IApplicationCreator"))

(defipc-command "nn::am::service::ISystemAppletProxy" 23 "GetAppletCommonFunctions"
  :out-objects ((out-obj0 "nn::am::service::IAppletCommonFunctions"))
  (sysmisc-give out-obj0 "nn::am::service::IAppletCommonFunctions"))

(defipc-command "nn::am::service::ISystemAppletProxy" 1000 "GetDebugFunctions"
  :out-objects ((out-obj0 "nn::am::service::IDebugFunctions"))
  (sysmisc-give out-obj0 "nn::am::service::IDebugFunctions"))

(defipc-command "nn::am::service::IWindowController" 0 "CreateWindow"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::am::service::IAudioController"))
  (sysmisc-give out-obj0 "nn::am::service::IAudioController"))

;;; ---- apm (1 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::apm::ISession" 2 "SetCpuOverclockEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

;;; ---- audio (1 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::audio::detail::IAudioDevice" 21 "IsActiveOutputDeviceEstimatedLowLatency"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

;;; ---- audioctr (19 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::audioctrl::detail::IAudioController" 6 "IsTargetConnected"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::audioctrl::detail::IAudioController" 22 "NotifyHeadphoneVolumeWarningDisplayedEvent"
  rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 23 "SetSystemOutputMasterVolume"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-audctl-master-vol* (wr32 in-raw)) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 24 "GetSystemOutputMasterVolume"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-audctl-master-vol*) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 25 "GetAudioVolumeDataForPlayReport"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 30 "SetSpeakerAutoMuteEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-audctl-automute* (wr8 in-raw)) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 31 "IsSpeakerAutoMuteEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-audctl-automute*) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 32 "GetActiveOutputTarget"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-audctl-target*) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 33 "GetTargetDeviceInfo"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 34 "AcquireTargetNotification"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::audioctrl::detail::IAudioController" 40 "GetSystemInformationForDebug"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 42 "SetNativeVolumeForDebug"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 43 "Cmd43"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 5000 "Cmd5000"
  :out-objects ((out-obj0 "nn::audioctrl::detail::IAudioController"))
  (sysmisc-give out-obj0 "nn::audioctrl::detail::IAudioController"))

(defipc-command "nn::audioctrl::detail::IAudioController" 10100 "GetAudioVolumeDataForPlayReport_10100"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 10101 "BindAudioVolumeUpdateEventForPlayReport"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::audioctrl::detail::IAudioController" 10200 "Cmd10200"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 50003 "SetForceOverrideExternalDeviceNameForDebug"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::audioctrl::detail::IAudioController" 50004 "ClearForceOverrideExternalDeviceNameForDebug"
  rc-ok)

;;; ---- bcat (38 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::bcat::ipc::IBcatService" 10100 "RequestSyncDeliveryCache"
  :out-objects ((out-obj0 "nn::bcat::ipc::IDeliveryCacheProgressService"))
  (sysmisc-give out-obj0 "nn::bcat::ipc::IDeliveryCacheProgressService"))

(defipc-command "nn::bcat::ipc::IBcatService" 10101 "RequestSyncDeliveryCacheWithDirectoryName"
  :args ((in-raw (bytes #x20 8)))
  :out-objects ((out-obj0 "nn::bcat::ipc::IDeliveryCacheProgressService"))
  (sysmisc-give out-obj0 "nn::bcat::ipc::IDeliveryCacheProgressService"))

(defipc-command "nn::bcat::ipc::IBcatService" 10200 "CancelSyncDeliveryCacheRequest"
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 20100 "RequestSyncDeliveryCacheWithApplicationId"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::bcat::ipc::IDeliveryCacheProgressService"))
  (sysmisc-give out-obj0 "nn::bcat::ipc::IDeliveryCacheProgressService"))

(defipc-command "nn::bcat::ipc::IBcatService" 20101 "RequestSyncDeliveryCacheWithApplicationIdAndDirectoryName"
  :args ((in-raw (bytes #x30 8)))
  :out-objects ((out-obj0 "nn::bcat::ipc::IDeliveryCacheProgressService"))
  (sysmisc-give out-obj0 "nn::bcat::ipc::IDeliveryCacheProgressService"))

(defipc-command "nn::bcat::ipc::IBcatService" 20300 "GetDeliveryCacheStorageUpdateNotifier"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::bcat::ipc::INotifierService"))
  (sysmisc-give out-obj0 "nn::bcat::ipc::INotifierService"))

(defipc-command "nn::bcat::ipc::IBcatService" 20301 "RequestSuspendDeliveryTask"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::bcat::ipc::IDeliveryTaskSuspensionService"))
  (sysmisc-give out-obj0 "nn::bcat::ipc::IDeliveryTaskSuspensionService"))

(defipc-command "nn::bcat::ipc::IBcatService" 20400 "RegisterSystemApplicationDeliveryTask"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 20401 "UnregisterSystemApplicationDeliveryTask"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 20410 "SetSystemApplicationDeliveryTaskTimer"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 30100 "SetPassphrase"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 30200 "RegisterDeliveryTask"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 30201 "UnregisterDeliveryTask"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 30202 "BlockDeliveryTask"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 30203 "UnblockDeliveryTask"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 30210 "SetDeliveryTaskTimer"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 30300 "RegisterSystemApplicationDeliveryTasks"
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 90100 "GetDeliveryTaskList"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 90101 "GetDeliveryTaskListForSystem"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 90200 "GetDeliveryList"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 90201 "ClearDeliveryCacheStorage"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 90202 "ClearDeliveryTaskSubscriptionStatus"
  rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 90300 "GetPushNotificationLog"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bcat::ipc::IBcatService" 90301 "GetDeliveryCacheStorageUsage"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::bcat::ipc::IDeliveryCacheDirectoryService" 0 "Open"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::bcat::ipc::IDeliveryCacheDirectoryService" 1 "Read"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bcat::ipc::IDeliveryCacheDirectoryService" 2 "GetCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bcat::ipc::IDeliveryCacheFileService" 0 "Open"
  :args ((in-raw (bytes #x40 8)))
  rc-ok)

(defipc-command "nn::bcat::ipc::IDeliveryCacheFileService" 1 "Read"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::bcat::ipc::IDeliveryCacheFileService" 2 "GetSize"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::bcat::ipc::IDeliveryCacheFileService" 3 "GetDigest"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::bcat::ipc::IDeliveryCacheProgressService" 0 "GetEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::bcat::ipc::IDeliveryCacheProgressService" 1 "GetImpl"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::bcat::ipc::IDeliveryCacheStorageService" 0 "CreateFileService"
  :out-objects ((out-obj0 "nn::bcat::ipc::IDeliveryCacheFileService"))
  (sysmisc-give out-obj0 "nn::bcat::ipc::IDeliveryCacheFileService"))

(defipc-command "nn::bcat::ipc::IDeliveryCacheStorageService" 1 "CreateDirectoryService"
  :out-objects ((out-obj0 "nn::bcat::ipc::IDeliveryCacheDirectoryService"))
  (sysmisc-give out-obj0 "nn::bcat::ipc::IDeliveryCacheDirectoryService"))

(defipc-command "nn::bcat::ipc::IDeliveryCacheStorageService" 10 "EnumerateDeliveryCacheDirectory"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bcat::ipc::IDeliveryTaskSuspensionService" 0 "GetEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::bcat::ipc::INotifierService" 0 "GetEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

;;; ---- bgtc (16 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::bgtc::IStateControlService" 3 "NotifyEnteringHalfAwake"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-bgtc-half-awake* (wr8 in-raw)) rc-ok)

(defipc-command "nn::bgtc::IStateControlService" 4 "NotifyLeavingHalfAwake"
  (setq *si-bgtc-half-awake* 0) rc-ok)

(defipc-command "nn::bgtc::IStateControlService" 5 "SetIsUsingSleepUnsupportedDevices"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-bgtc-sleep-unsup* (wr8 in-raw)) rc-ok)

(defipc-command "nn::bgtc::ITaskService" 1 "NotifyTaskStarting"
  rc-ok)

(defipc-command "nn::bgtc::ITaskService" 2 "NotifyTaskFinished"
  rc-ok)

(defipc-command "nn::bgtc::ITaskService" 4 "IsInHalfAwake"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-bgtc-half-awake*) rc-ok)

(defipc-command "nn::bgtc::ITaskService" 5 "NotifyClientName"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::bgtc::ITaskService" 6 "IsInFullAwake"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 (if (= *si-bgtc-half-awake* 0) 1 0)) rc-ok)

(defipc-command "nn::bgtc::ITaskService" 11 "ScheduleTask"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-bgtc-task-interval* (wr32 in-raw)) rc-ok)

(defipc-command "nn::bgtc::ITaskService" 12 "GetScheduledTaskInterval"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-bgtc-task-interval*) rc-ok)

(defipc-command "nn::bgtc::ITaskService" 13 "UnscheduleTask"
  rc-ok)

(defipc-command "nn::bgtc::ITaskService" 15 "SchedulePeriodicTask"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::bgtc::ITaskService" 16 "ScheduleStrictTask"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::bgtc::ITaskService" 102 "WillDisconnectNetworkWhenEnteringSleep"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0) rc-ok)

(defipc-command "nn::bgtc::ITaskService" 103 "WillStayHalfAwakeInsteadSleep"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-bgtc-stay-half*) rc-ok)

(defipc-command "nn::bgtc::ITaskService" 200 "EnableStayHalfAwake"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-bgtc-stay-half* (wr8 in-raw)) rc-ok)

;;; ---- bluetoot (137 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::bluetooth::IBluetoothDriver" 5 "GetAdapterProperties"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 6 "GetAdapterProperty"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 7 "SetAdapterProperty"
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 8 "StartInquiry"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 9 "StopInquiry"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 10 "CreateBond"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 11 "RemoveBond"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 12 "CancelBond"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 13 "RespondToPinRequest"
  :args ((in-raw (bytes #x17 1)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 14 "RespondToSspRequest"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 15 "GetEventInfo"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 16 "InitializeHid"
  :args ((in-raw (bytes #x2 2)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::bluetooth::IBluetoothDriver" 17 "OpenHidConnection"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 18 "CloseHidConnection"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 19 "WriteHidData"
  :args ((in-raw (bytes #x6 2)))
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 20 "WriteHidData2"
  :args ((in-raw (bytes #x6 2)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 21 "SetHidReport"
  :args ((in-raw (bytes #xc 4)))
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 22 "GetHidReport"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 23 "TriggerConnection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 24 "AddPairedDeviceInfo"
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 25 "GetPairedDeviceInfo"
  :args ((in-raw (bytes #x6 2)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 26 "FinalizeHid"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 27 "GetHidEventInfo"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 28 "SetTsi"
  :args ((in-raw (bytes #x7 1)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 29 "EnableBurstMode"
  :args ((in-raw (bytes #x7 1)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 30 "SetZeroRetransmission"
  :args ((in-raw (bytes #x6 2)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 31 "EnableMcMode"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 32 "EnableLlrScan"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 33 "DisableLlrScan"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 34 "EnableRadio"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 35 "SetVisibility"
  :args ((in-raw (bytes #x2 2)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 36 "EnableTbfcScan"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 37 "RegisterHidReportEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::bluetooth::IBluetoothDriver" 38 "GetHidReportEventInfo"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::bluetooth::IBluetoothDriver" 39 "GetLatestPlr"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 40 "GetPendingConnections"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 41 "GetChannelMap"
  :buffers ((buf0 #xa) (buf1 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 42 "EnableTxPowerBoostSetting"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 43 "IsTxPowerBoostSettingEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 44 "EnableAfhSetting"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 45 "IsAfhSettingEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 46 "InitializeBle"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::bluetooth::IBluetoothDriver" 47 "EnableBle"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 48 "DisableBle"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 49 "FinalizeBle"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 50 "SetBleVisibility"
  :args ((in-raw (bytes #x2 2)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 51 "SetBleConnectionParameter"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 52 "SetBleDefaultConnectionParameter"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 53 "SetBleAdvertiseData"
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 54 "SetBleAdvertiseParameter"
  :args ((in-raw (bytes #xa 2)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 55 "StartBleScan"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 56 "StopBleScan"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 57 "AddBleScanFilterCondition"
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 58 "DeleteBleScanFilterCondition"
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 59 "DeleteBleScanFilter"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 60 "ClearBleScanFilters"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 61 "EnableBleScanFilter"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 62 "RegisterGattClient"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 63 "UnregisterGattClient"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 64 "UnregisterAllGattClients"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 65 "ConnectGattServer"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 66 "CancelConnectGattServer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 67 "DisconnectGattServer"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 68 "GetGattAttribute"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 69 "GetGattService"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 70 "ConfigureAttMtu"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 71 "RegisterGattServer"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 72 "UnregisterGattServer"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 73 "ConnectGattClient"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 74 "DisconnectGattClient"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 75 "AddGattService"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 76 "EnableGattService"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 77 "AddGattCharacteristic"
  :args ((in-raw (bytes #x2c 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 78 "AddGattDescriptor"
  :args ((in-raw (bytes #x2c 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 79 "GetBleManagedEventInfo"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 80 "GetGattFirstCharacteristic"
  :args ((in-raw (bytes #x34 4)))
  :outs ((out-raw (bytes #x1c 4)))
  (sysh-zero-out out-raw 28) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 81 "GetGattNextCharacteristic"
  :args ((in-raw (bytes #x4c 4)))
  :outs ((out-raw (bytes #x1c 4)))
  (sysh-zero-out out-raw 28) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 82 "GetGattFirstDescriptor"
  :args ((in-raw (bytes #x4c 4)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 83 "GetGattNextDescriptor"
  :args ((in-raw (bytes #x64 4)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 84 "RegisterGattManagedDataPath"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 85 "UnregisterGattManagedDataPath"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 86 "RegisterGattHidDataPath"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 87 "UnregisterGattHidDataPath"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 88 "RegisterGattDataPath"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 89 "UnregisterGattDataPath"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 90 "ReadGattCharacteristic"
  :args ((in-raw (bytes #x38 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 91 "ReadGattDescriptor"
  :args ((in-raw (bytes #x50 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 92 "WriteGattCharacteristic"
  :args ((in-raw (bytes #x38 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 93 "WriteGattDescriptor"
  :args ((in-raw (bytes #x50 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 94 "RegisterGattNotification"
  :args ((in-raw (bytes #x38 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 95 "UnregisterGattNotification"
  :args ((in-raw (bytes #x38 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 96 "GetLeHidEventInfo"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 97 "RegisterBleHidEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::bluetooth::IBluetoothDriver" 98 "SetBleScanParameter"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 99 "MoveToSecondaryPiconet"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 100 "IsBluetoothEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 101 "ForceEnableBluetooth"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 102 "EnableBluetoothStub"
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 128 "AcquireAudioEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::bluetooth::IBluetoothDriver" 129 "GetAudioEventInfo"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 130 "OpenAudioConnection"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 131 "CloseAudioConnection"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 132 "OpenAudioOut"
  :args ((in-raw (bytes #x6 2)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 133 "CloseAudioOut"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 134 "AcquireAudioOutStateChangedEvent"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::bluetooth::IBluetoothDriver" 135 "StartAudioOut"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 136 "StopAudioOut"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 137 "GetAudioOutState"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 138 "GetAudioOutFeedingCodec"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 139 "GetAudioOutFeedingParameter"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #xc 4)))
  (sysh-zero-out out-raw 12) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 140 "AcquireAudioOutBufferAvailableEvent"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::bluetooth::IBluetoothDriver" 141 "SendAudioData"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 142 "AcquireAudioControlInputStateChangedEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::bluetooth::IBluetoothDriver" 143 "GetAudioControlInputState"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 146 "CloseAudioControlInput"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 147 "RegisterAudioControlNotification"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 148 "SendAudioControlPassthroughCommand"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 149 "SendAudioControlSetAbsoluteVolumeCommand"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 150 "AcquireAudioSinkVolumeLocallyChangedEvent"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::bluetooth::IBluetoothDriver" 151 "AcquireAudioSinkVolumeUpdateRequestCompletedEvent"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::bluetooth::IBluetoothDriver" 152 "GetAudioSinkVolume"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 153 "RequestUpdateAudioSinkVolume"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 154 "IsAudioSinkVolumeSupported"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 155 "IsAudioSinkVolumeSupported2"
  :args ((in-raw (bytes #x6 2)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 256 "IsManufacturingMode"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 257 "EmulateBluetoothCrash"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothDriver" 258 "GetBleChannelMap"
  :buffers ((buf0 #xa) (buf1 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothUser" 0 "LeClientReadCharacteristic"
  :args ((pid pid) (in-raw (bytes #x38 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothUser" 1 "LeClientReadDescriptor"
  :args ((pid pid) (in-raw (bytes #x50 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothUser" 2 "LeClientWriteCharacteristic"
  :args ((pid pid) (in-raw (bytes #x38 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothUser" 3 "LeClientWriteDescriptor"
  :args ((pid pid) (in-raw (bytes #x50 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothUser" 4 "LeClientRegisterNotification"
  :args ((pid pid) (in-raw (bytes #x38 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothUser" 5 "LeClientDeregisterNotification"
  :args ((pid pid) (in-raw (bytes #x38 8)))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothUser" 6 "SetLeResponse"
  :args ((pid pid) (in-raw (bytes #x30 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothUser" 7 "LeSendIndication"
  :args ((pid pid) (in-raw (bytes #x30 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::bluetooth::IBluetoothUser" 8 "GetLeEventInfo"
  :args ((pid pid))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bluetooth::IBluetoothUser" 9 "RegisterBleEvent"
  :args ((pid pid))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

;;; ---- bpc (8 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::bpc::IBoardPowerControlManager" 0 "ShutdownSystem"
  rc-ok)

(defipc-command "nn::bpc::IBoardPowerControlManager" 1 "RebootSystem"
  rc-ok)

(defipc-command "nn::bpc::IBoardPowerControlManager" 2 "GetWakeupReason"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bpc::IBoardPowerControlManager" 3 "GetShutdownReason"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bpc::IBoardPowerControlManager" 5 "GetPowerEvent"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::bpc::IBoardPowerControlManager" 7 "GetPowerButtonEvent"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::bpc::IBoardPowerControlManager" 14 "GetPowerButton"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::bpc::IBoardPowerControlManager" 15 "SetUpRtcResetOnShutdown"
  (setq *si-bpc-rtc-reset* 1) rc-ok)

;;; ---- btm (154 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::btm::IBtm" 0 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::btm::IBtm" 1 "GetHostDeviceProperty"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::btm::IBtm" 2 "AcquireDeviceConditionEvent"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (sysmisc-event out-handle0 0))

(defipc-command "nn::btm::IBtm" 3 "GetDeviceCondition"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::btm::IBtm" 4 "SetBurstMode"
  :args ((in-raw (bytes #x7 1)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 5 "SetSlotMode"
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::btm::IBtm" 7 "SetWlanMode"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-4* (wr32 in-raw)) rc-ok)

(defipc-command "nn::btm::IBtm" 8 "AcquireDeviceInfoEvent"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (sysmisc-event out-handle0 0))

(defipc-command "nn::btm::IBtm" 9 "GetDeviceInfo"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::btm::IBtm" 10 "AddDeviceInfo"
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::btm::IBtm" 11 "RemoveDeviceInfo"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 12 "IncreaseDeviceInfoOrder"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 13 "TriggerConnection"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 14 "EnableRadio"
  rc-ok)

(defipc-command "nn::btm::IBtm" 15 "DisableRadio"
  rc-ok)

(defipc-command "nn::btm::IBtm" 16 "HidDisconnect"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 17 "HidSetRetransmissionMode"
  :args ((in-raw (bytes #x6 2)))
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::btm::IBtm" 18 "AcquireAwakeReqEvent"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (sysmisc-event out-handle0 0))

(defipc-command "nn::btm::IBtm" 19 "AcquireConnectionTriggerEvent"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (sysmisc-event out-handle0 0))

(defipc-command "nn::btm::IBtm" 20 "IsConnectionTriggered"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 21 "EnableSlotSaving"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 22 "ProtectDeviceInfo"
  :args ((in-raw (bytes #x7 1)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 23 "AcquireBleScanEvent"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (sysmisc-event out-handle0 0))

(defipc-command "nn::btm::IBtm" 24 "GetBleScanParameterGeneral"
  :args ((in-raw (bytes #x2 2)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::btm::IBtm" 25 "GetBleScanParameterSmartDevice"
  :args ((in-raw (bytes #x2 2)))
  :outs ((out-raw (bytes #x14 4)))
  (sysh-zero-out out-raw 20) rc-ok)

(defipc-command "nn::btm::IBtm" 26 "StartBleScanForGeneral"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 27 "StopBleScanForGeneral"
  rc-ok)

(defipc-command "nn::btm::IBtm" 28 "GetBleScanResultsForGeneral"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 29 "StartBleScanForPairedDevice"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 30 "StopBleScanForPairedDevice"
  rc-ok)

(defipc-command "nn::btm::IBtm" 31 "StartBleScanForSmartDevice"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 32 "StopBleScanForSmartDevice"
  rc-ok)

(defipc-command "nn::btm::IBtm" 33 "GetBleScanResultsForSmartDevice"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 34 "AcquireBleConnectionEvent"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (sysmisc-event out-handle0 0))

(defipc-command "nn::btm::IBtm" 35 "BleConnect"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 36 "BleOverrideConnection"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 37 "BleDisconnect"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 38 "BleGetConnectionState"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 39 "BleGetGattClientConditionList"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::btm::IBtm" 40 "AcquireBlePairingEvent"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (sysmisc-event out-handle0 0))

(defipc-command "nn::btm::IBtm" 41 "BlePairDevice"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 42 "BleUnpairDeviceOnBoth"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 43 "BleUnpairDevice"
  :args ((in-raw (bytes #xe 2)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 44 "BleGetPairedAddresses"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 45 "AcquireBleServiceDiscoveryEvent"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (sysmisc-event out-handle0 0))

(defipc-command "nn::btm::IBtm" 46 "GetGattServices"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 47 "GetGattService"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x1a))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 48 "GetGattIncludedServices"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 49 "GetBelongingService"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 50 "GetGattCharacteristics"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 51 "GetGattDescriptors"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 52 "AcquireBleMtuConfigEvent"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (sysmisc-event out-handle0 0))

(defipc-command "nn::btm::IBtm" 53 "ConfigureBleMtu"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 54 "GetBleMtu"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::btm::IBtm" 55 "RegisterBleGattDataPath"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 56 "UnregisterBleGattDataPath"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 57 "RegisterAppletResourceUserId"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 58 "UnregisterAppletResourceUserId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 59 "SetAppletResourceUserId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 60 "AcquireBleConnectionParameterUpdateEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::btm::IBtm" 61 "SetCeLength"
  :args ((in-raw (bytes #x44 4)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 62 "EnsureSlotExpansion"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 63 "IsSlotExpansionEnsured"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 64 "CancelConnectionTrigger"
  rc-ok)

(defipc-command "nn::btm::IBtm" 65 "GetConnectionCapacity"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::btm::IBtm" 66 "GetWlanMode"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-4*) rc-ok)

(defipc-command "nn::btm::IBtm" 67 "IsSlotSavingEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 68 "IsSlotSavingForPairingEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 69 "AcquireAudioDeviceConnectionEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::btm::IBtm" 70 "GetConnectedAudioDevices"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::btm::IBtm" 71 "SetAudioSourceVolume"
  :args ((in-raw (bytes #x7 1)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 72 "GetAudioSourceVolume"
  :args ((in-raw (bytes #x6 2)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 73 "RequestAudioDeviceConnectionRejection"
  rc-ok)

(defipc-command "nn::btm::IBtm" 74 "CancelAudioDeviceConnectionRejection"
  rc-ok)

(defipc-command "nn::btm::IBtm" 75 "GetPairedAudioDevices"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::btm::IBtm" 76 "SetWlanModeWithOption"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 100 "AcquireConnectionDisallowedEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::btm::IBtm" 101 "GetUsecaseViolationFactor"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::btm::IBtm" 110 "GetShortenedDeviceInfo"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::btm::IBtm" 111 "AcquirePairingCountUpdateEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::btm::IBtm" 114 "IsFirstAudioControlConnection"
  :args ((in-raw (bytes #x6 2)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtm" 115 "GetShortenedDeviceCondition"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::btm::IBtm" 116 "SetAudioSinkVolume"
  :args ((in-raw (bytes #x7 1)))
  rc-ok)

(defipc-command "nn::btm::IBtm" 117 "GetAudioSinkVolume"
  :args ((in-raw (bytes #x6 2)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmDebug" 0 "AcquireDiscoveryEvent"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (sysmisc-event out-handle0 0))

(defipc-command "nn::btm::IBtmDebug" 1 "StartDiscovery"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::btm::IBtmDebug" 2 "CancelDiscovery"
  rc-ok)

(defipc-command "nn::btm::IBtmDebug" 3 "IsDiscoveryEnabled"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::btm::IBtmDebug" 4 "CreateBond"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::btm::IBtmDebug" 5 "CancelBond"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::btm::IBtmDebug" 6 "SetTsiMode"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::btm::IBtmDebug" 7 "GeneralTest"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::btm::IBtmDebug" 8 "HidConnect"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::btm::IBtmDebug" 9 "GeneralGet"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::btm::IBtmDebug" 10 "GetGattClientDisconnectionReason"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::btm::IBtmDebug" 11 "GetBleConnectionParameter"
  :args ((in-raw (bytes #xc 4)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::btm::IBtmDebug" 12 "GetBleConnectionParameterRequest"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::btm::IBtmDebug" 13 "GetDiscoveredDevice"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #xa 2)))
  (sysh-zero-out out-raw 10) rc-ok)

(defipc-command "nn::btm::IBtmDebug" 14 "SleepAwakeLoopTest"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::btm::IBtmDebug" 15 "SleepTest"
  rc-ok)

(defipc-command "nn::btm::IBtmDebug" 16 "MinimumAwakeTest"
  rc-ok)

(defipc-command "nn::btm::IBtmDebug" 17 "ForceEnableBtm"
  rc-ok)

(defipc-command "nn::btm::IBtmSystem" 0 "GetCore"
  :out-objects ((out-obj0 "nn::btm::IBtmSystemCore"))
  (sysmisc-give out-obj0 "nn::btm::IBtmSystemCore"))

(defipc-command "nn::btm::IBtmSystemCore" 0 "StartGamepadPairing"
  rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 1 "CancelGamepadPairing"
  rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 2 "ClearGamepadPairingDatabase"
  rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 3 "GetPairedGamepadCount"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 4 "EnableRadio"
  rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 5 "DisableRadio"
  rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 6 "IsRadioEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-btm-radio-on*) rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 7 "AcquireRadioEvent"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (sysmisc-event out-handle0 0))

(defipc-command "nn::btm::IBtmSystemCore" 8 "AcquireGamepadPairingEvent"
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 1) (sysmisc-event out-handle0 0))

(defipc-command "nn::btm::IBtmSystemCore" 9 "IsGamepadPairingStarted"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 10 "StartAudioDeviceDiscovery"
  rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 11 "StopAudioDeviceDiscovery"
  rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 12 "IsDiscoveryingAudioDevice"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 13 "GetDiscoveredAudioDevice"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 14 "AcquireAudioDeviceConnectionEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::btm::IBtmSystemCore" 15 "ConnectAudioDevice"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 16 "IsConnectingAudioDevice"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 17 "GetConnectedAudioDevices"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 18 "DisconnectAudioDevice"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 19 "AcquirePairedAudioDeviceInfoChangedEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::btm::IBtmSystemCore" 20 "GetPairedAudioDevices"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 21 "RemoveAudioDevicePairing"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 22 "RequestAudioDeviceConnectionRejection"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::btm::IBtmSystemCore" 23 "CancelAudioDeviceConnectionRejection"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 1 "GetBleScanFilterParameter"
  :args ((in-raw (bytes #x2 2)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 2 "GetBleScanFilterParameter2"
  :args ((in-raw (bytes #x2 2)))
  :outs ((out-raw (bytes #x14 4)))
  (sysh-zero-out out-raw 20) rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 3 "StartBleScanForGeneral_2"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 4 "StopBleScanForGeneral_2"
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 5 "GetBleScanResultsForGeneral_2"
  :args ((pid pid))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 6 "StartBleScanForPaired_2"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 7 "StopBleScanForPaired_2"
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 8 "StartBleScanForSmartDevice_2"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 9 "StopBleScanForSmartDevice_2"
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 10 "GetBleScanResultsForSmartDevice_2"
  :args ((pid pid))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 18 "BleConnect_2"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 19 "BleDisconnect_2"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 20 "BleGetConnectionState_2"
  :args ((pid pid))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 22 "BlePairDevice_2"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 23 "BleUnPairDevice_2"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 24 "BleUnPairDevice2"
  :args ((in-raw (bytes #xe 2)))
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 25 "BleGetPairedDevices"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 27 "GetGattServices_2"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 28 "GetGattService_2"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  :buffers ((buf0 #x1a))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 29 "GetGattIncludedServices_2"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 30 "GetBelongingGattService"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 31 "GetGattCharacteristics_2"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 32 "GetGattDescriptors_2"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 34 "ConfigureBleMtu_2"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 35 "GetBleMtu_2"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 36 "RegisterBleGattDataPath_2"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::btm::IBtmUserCore" 37 "UnregisterBleGattDataPath_2"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  rc-ok)

;;; ---- capsrv (160 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::capsrv::sf::IAlbumAccessorApplicationSession" 2001 "OpenAlbumMovieReadStream"
  :args ((pid pid) (in-raw (bytes #x30 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorApplicationSession" 2002 "CloseAlbumMovieReadStream"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorApplicationSession" 2003 "GetAlbumMovieReadStreamMovieDataSize"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorApplicationSession" 2004 "ReadMovieDataFromAlbumMovieReadStream"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorApplicationSession" 2005 "GetAlbumMovieReadStreamBrokenReason"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 0 "GetAlbumFileCount"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 1 "GetAlbumFileList"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 2 "LoadAlbumFile"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 3 "DeleteAlbumFile"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 4 "StorageCopyAlbumFile"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 5 "IsAlbumMounted"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 6 "GetAlbumUsage"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 7 "GetAlbumFileSize"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 8 "LoadAlbumFileThumbnail"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 9 "LoadAlbumScreenShotImage"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x46) (buf1 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 10 "LoadAlbumScreenShotThumbnailImage"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x46) (buf1 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 11 "GetAlbumEntryFromApplicationAlbumEntry"
  :args ((in-raw (bytes #x28 8)))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 12 "LoadAlbumScreenShotImageEx"
  :args ((in-raw (bytes #x38 8)))
  :buffers ((buf0 #x46) (buf1 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 13 "LoadAlbumScreenShotThumbnailImageEx"
  :args ((in-raw (bytes #x38 8)))
  :buffers ((buf0 #x46) (buf1 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 14 "LoadAlbumScreenShotImageEx0"
  :args ((in-raw (bytes #x38 8)))
  :buffers ((buf0 #x46) (buf1 #x6))
  :outs ((out-raw (bytes #x50 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 80) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 15 "GetAlbumUsage3"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x48 8)))
  (sysh-zero-out out-raw 72) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 16 "GetAlbumMountResult"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 17 "GetAlbumUsage16"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 18 "GetAppletProgramIdTable"
  :buffers ((buf0 #x46))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 19 "GetAlbumFileName"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 20 "Cmd20"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 100 "GetAlbumFileCountEx0"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 101 "GetAlbumFileListEx0"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 110 "GetAlbumFileListEx1"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 120 "GetAlbumFileListEx2"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6) (buf1 #x21))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 121 "Cmd121"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 122 "Cmd122"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 123 "Cmd123"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 130 "LoadAlbumFileRawData"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 140 "GetAlbumFileCreatedEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 141 "Cmd141"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 150 "LoadAlbumSystemReservedInfo"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 151 "Cmd151"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x16))
  :outs ((out-raw (bytes #x40 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 64) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 160 "Cmd160"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 170 "Cmd170"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 171 "Cmd171"
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 172 "Cmd172"
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 301 "GetLastOverlayScreenShotThumbnail"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x20 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 302 "GetLastOverlayMovieThumbnail"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x20 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 401 "GetAutoSavingStorage"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 501 "GetRequiredStorageSpaceSizeToCopyAll"
  :args ((in-raw (bytes #x2 2)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 502 "Cmd502"
  :args ((in-raw (bytes #x2 2)))
  :buffers ((buf0 #x5) (buf1 #x6))
  (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 600 "Cmd600"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 1001 "LoadAlbumScreenShotThumbnailImageEx0"
  :args ((in-raw (bytes #x38 8)))
  :buffers ((buf0 #x46) (buf1 #x6))
  :outs ((out-raw (bytes #x50 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 80) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 1002 "LoadAlbumScreenShotImageEx1"
  :args ((in-raw (bytes #x38 8)))
  :buffers ((buf0 #x16) (buf1 #x46) (buf2 #x6))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysmisc-zero-buf buf2 buf2-size) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 1003 "LoadAlbumScreenShotThumbnailImageEx1"
  :args ((in-raw (bytes #x38 8)))
  :buffers ((buf0 #x16) (buf1 #x46) (buf2 #x6))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysmisc-zero-buf buf2 buf2-size) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 8001 "ForceAlbumUnmounted"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 8002 "ResetAlbumMountStatus"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 8011 "RefreshAlbumCache"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 8012 "GetAlbumCache"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 8013 "GetAlbumCacheEx"
  :args ((in-raw (bytes #x2 2)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 8021 "GetAlbumEntryFromApplicationAlbumEntryAruid"
  :args ((pid pid) (in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 8022 "Cmd8022"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 8031 "Cmd8031"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 8032 "Cmd8032"
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 10011 "SetInternalErrorConversionEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 50000 "LoadMakerNoteInfoForDebug"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 50001 "Cmd50001"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 50010 "Cmd50010"
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 50011 "GetAlbumAccessResultForDebug"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-5*) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 50012 "SetAlbumAccessResultForDebug"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-5* (wr32 in-raw)) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 50021 "Cmd50021"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 50022 "Cmd50022"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 50023 "Cmd50023"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 50024 "Cmd50024"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x45))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 50031 "Cmd50031"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 50032 "Cmd50032"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorService" 60002 "OpenAccessorSession"
  :args ((pid pid))
  :out-objects ((out-obj0 "nn::capsrv::sf::IAlbumAccessorSession"))
  (sysmisc-give out-obj0 "nn::capsrv::sf::IAlbumAccessorSession"))

(defipc-command "nn::capsrv::sf::IAlbumAccessorSession" 2001 "OpenAlbumMovieReadStream"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorSession" 2002 "CloseAlbumMovieReadStream"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorSession" 2003 "GetAlbumMovieReadStreamMovieDataSize"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorSession" 2004 "ReadMovieDataFromAlbumMovieReadStream"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorSession" 2005 "GetAlbumMovieReadStreamBrokenReason"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorSession" 2006 "GetAlbumMovieReadStreamImageDataSize"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorSession" 2007 "ReadImageDataFromAlbumMovieReadStream"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorSession" 2008 "ReadFileAttributeFromAlbumMovieReadStream"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x40 8)))
  (sysh-zero-out out-raw 64) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorSession" 2009 "Cmd2009"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumAccessorSession" 5000 "Cmd5000"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 103 "DeleteAlbumFileByAruid"
  :args ((pid pid) (in-raw (bytes #x38 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 104 "GetAlbumFileSizeByAruid"
  :args ((pid pid) (in-raw (bytes #x30 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 105 "DeleteAlbumFileByAruidForDebug"
  :args ((pid pid) (in-raw (bytes #x30 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 110 "LoadAlbumScreenShotImageByAruid"
  :args ((pid pid) (in-raw (bytes #x50 8)))
  :buffers ((buf0 #x16) (buf1 #x46) (buf2 #x6))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysmisc-zero-buf buf2 buf2-size) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 120 "LoadAlbumScreenShotThumbnailImageByAruid"
  :args ((pid pid) (in-raw (bytes #x50 8)))
  :buffers ((buf0 #x16) (buf1 #x46) (buf2 #x6))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysmisc-zero-buf buf2 buf2-size) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 130 "PrecheckToCreateContentsByAruid"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 140 "GetAlbumFileList1AafeAruidDeprecated"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 141 "GetAlbumFileList2AafeUidAruidDeprecated"
  :args ((pid pid) (in-raw (bytes #x28 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 142 "GetAlbumFileList3AaeAruidDeprecated"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 143 "GetAlbumFileList4AaeUidAruidDeprecated"
  :args ((pid pid) (in-raw (bytes #x28 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 144 "GetAllAlbumFileList3AaeAruidDeprecated"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumApplicationService" 148 "Cmd148"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2001 "OpenAlbumMovieReadStream"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2002 "CloseAlbumMovieReadStream"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2003 "GetAlbumMovieReadStreamMovieDataSize"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2004 "ReadMovieDataFromAlbumMovieReadStream"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2005 "GetAlbumMovieReadStreamBrokenReason"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2006 "GetAlbumMovieReadStreamImageDataSize"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2007 "ReadImageDataFromAlbumMovieReadStream"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2008 "ReadFileAttributeFromAlbumMovieReadStream"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x40 8)))
  (sysh-zero-out out-raw 64) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2009 "Cmd2009"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2401 "OpenAlbumMovieWriteStream"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2402 "FinishAlbumMovieWriteStream"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2403 "CommitAlbumMovieWriteStream"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2404 "DiscardAlbumMovieWriteStream"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2405 "DiscardAlbumMovieWriteStreamNoDelete"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2406 "CommitAlbumMovieWriteStreamEx"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2411 "StartAlbumMovieWriteStreamDataSection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2412 "EndAlbumMovieWriteStreamDataSection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2413 "StartAlbumMovieWriteStreamMetaSection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2414 "EndAlbumMovieWriteStreamMetaSection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2421 "ReadDataFromAlbumMovieWriteStream"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2422 "WriteDataToAlbumMovieWriteStream"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2424 "WriteMetaToAlbumMovieWriteStream"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2431 "GetAlbumMovieWriteStreamBrokenReason"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2433 "GetAlbumMovieWriteStreamDataSize"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2434 "SetAlbumMovieWriteStreamDataSize"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 2436 "Cmd2436"
  :args ((in-raw (bytes #x48 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IAlbumControlSession" 5000 "Cmd5000"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IDecoderControlService" 3001 "DecodeJpeg"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x46) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::capsrv::sf::IDecoderControlService" 4001 "ShrinkJpeg"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x46) (buf1 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IDecoderControlService" 4002 "ShrinkJpegEx"
  :args ((in-raw (bytes #x30 8)))
  :buffers ((buf0 #x46) (buf1 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotApplicationService" 201 "SaveScreenShot"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x45))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1 "CaptureRawImageRgba32IntoArray"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x46))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 2 "CaptureRawImageRgba32IntoArrayWithTimeout"
  :args ((in-raw (bytes #x30 8)))
  :buffers ((buf0 #x46))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 3 "AttachSharedBufferToCaptureModule"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 5 "CaptureRawImageToAttachedSharedBuffer"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 210 "SaveScreenShotEx2ViaAm"
  :args ((in-raw (bytes #x50 8)))
  :buffers ((buf0 #x15) (buf1 #x15) (buf2 #x45))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1004 "RequestTakingScreenShotEx1"
  :args ((in-raw (bytes #x70 8)))
  :buffers ((buf0 #x15) (buf1 #x15))
  rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1009 "CancelTakingScreenShot"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1010 "SetTakingScreenShotCancelState"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1011 "NotifyTakingScreenShotRefused"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1012 "NotifyTakingScreenShotFailed"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1100 "Cmd1100"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x45))
  rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1101 "SetupOverlayMovieThumbnail"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x46) (buf1 #x46))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1106 "CreateProtoMovieMetaDataNv12Ex2"
  :args ((in-raw (bytes #x78 8)))
  :buffers ((buf0 #x15) (buf1 #x15) (buf2 #x15) (buf3 #x6) (buf4 #x46) (buf5 #x46))
  :outs ((out-raw (bytes #x18 8)))
  (sysmisc-zero-buf buf3 buf3-size) (sysmisc-zero-buf buf4 buf4-size) (sysmisc-zero-buf buf5 buf5-size) (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1107 "CreateProtoMovieMetaDataRgbaEx2"
  :args ((in-raw (bytes #x78 8)))
  :buffers ((buf0 #x15) (buf1 #x15) (buf2 #x15) (buf3 #x6) (buf4 #x45))
  :outs ((out-raw (bytes #x18 8)))
  (sysmisc-zero-buf buf3 buf3-size) (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1108 "Cmd1108"
  :args ((in-raw (bytes #x80 8)))
  :buffers ((buf0 #x15) (buf1 #x15) (buf2 #x15) (buf3 #x6))
  :outs ((out-raw (bytes #x18 8)))
  (sysmisc-zero-buf buf3 buf3-size) (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1109 "Cmd1109"
  :args ((in-raw (bytes #x78 8)))
  :buffers ((buf0 #x15) (buf1 #x15) (buf2 #x15) (buf3 #x6) (buf4 #x45) (buf5 #x45))
  :outs ((out-raw (bytes #x18 8)))
  (sysmisc-zero-buf buf3 buf3-size) (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1110 "Cmd1110"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x45) (buf2 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf2 buf2-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1111 "Cmd1111"
  :args ((in-raw (bytes #x80 8)))
  :buffers ((buf0 #x15) (buf1 #x15) (buf2 #x6) (buf3 #x46) (buf4 #x46))
  :outs ((out-raw (bytes #x18 8)))
  (sysmisc-zero-buf buf2 buf2-size) (sysmisc-zero-buf buf3 buf3-size) (sysmisc-zero-buf buf4 buf4-size) (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1112 "Cmd1112"
  :args ((in-raw (bytes #x80 8)))
  :buffers ((buf0 #x15) (buf1 #x15) (buf2 #x6) (buf3 #x45))
  :outs ((out-raw (bytes #x18 8)))
  (sysmisc-zero-buf buf2 buf2-size) (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1113 "Cmd1113"
  :args ((in-raw (bytes #x88 8)))
  :buffers ((buf0 #x15) (buf1 #x15) (buf2 #x6))
  :outs ((out-raw (bytes #x18 8)))
  (sysmisc-zero-buf buf2 buf2-size) (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1114 "Cmd1114"
  :args ((in-raw (bytes #x80 8)))
  :buffers ((buf0 #x15) (buf1 #x15) (buf2 #x6) (buf3 #x45) (buf4 #x45))
  :outs ((out-raw (bytes #x18 8)))
  (sysmisc-zero-buf buf2 buf2-size) (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1201 "OpenRawScreenShotReadStream"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1202 "CloseRawScreenShotReadStream"
  rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1203 "ReadRawScreenShotReadStream"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 1204 "CaptureCrashScreenShot"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x46))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotControlService" 9000 "Cmd9000"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotService" 201 "SaveScreenShot"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x45))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotService" 202 "SaveEditedScreenShot"
  :args ((in-raw (bytes #x38 8)))
  :buffers ((buf0 #x45) (buf1 #x45))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotService" 203 "SaveScreenShotEx0"
  :args ((pid pid) (in-raw (bytes #x48 8)))
  :buffers ((buf0 #x45))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotService" 204 "SaveEditedScreenShotEx0"
  :args ((in-raw (bytes #x78 8)))
  :buffers ((buf0 #x45) (buf1 #x45))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotService" 206 "SaveEditedScreenShotEx1"
  :args ((in-raw (bytes #x78 8)))
  :buffers ((buf0 #x15) (buf1 #x45) (buf2 #x45))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotService" 208 "SaveScreenShotOfMovieEx1"
  :args ((in-raw (bytes #x78 8)))
  :buffers ((buf0 #x15) (buf1 #x45) (buf2 #x45))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotService" 1000 "RequestTakingScreenShotForApplet"
  :args ((in-raw (bytes #x70 8)))
  :buffers ((buf0 #x15) (buf1 #x15))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::capsrv::sf::IScreenShotService" 2000 "Cmd2000"
  :args ((in-raw (bytes #x70 8)))
  :buffers ((buf0 #x15) (buf1 #x15))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

;;; ---- clkrst (17 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::clkrst::IClkrstManager" 1 "GetTemperatureThresholds"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::clkrst::IClkrstManager" 2 "NotifyTemperature"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::clkrst::IClkrstManager" 3 "GetClkrstStateTable"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::clkrst::IClkrstManager" 4 "GetClkrstStateTableUpdateEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::clkrst::IClkrstManager" 5 "GetClkrstStateTableCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::clkrst::IClkrstManager" 6 "PrintClockTree"
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 2 "AssertReset"
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 3 "DeassertReset"
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 4 "EnablePower"
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 5 "DisablePower"
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 9 "SetMinimumVoltageClockRate"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 10 "GetPossibleClockRates"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 11 "GetDvfsTable"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22) (buf1 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 12 "IsParentClock"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 13 "SetParentClock"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 14 "Cmd14"
  rc-ok)

(defipc-command "nn::clkrst::IClkrstSession" 15 "Cmd15"
  rc-ok)

;;; ---- erpt (25 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::erpt::sf::IAttachment" 0 "Open"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::erpt::sf::IAttachment" 1 "Read"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::erpt::sf::IAttachment" 2 "SetFlags"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-6* (wr32 in-raw)) rc-ok)

(defipc-command "nn::erpt::sf::IAttachment" 3 "GetFlags"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-6*) rc-ok)

(defipc-command "nn::erpt::sf::IAttachment" 4 "Close"
  rc-ok)

(defipc-command "nn::erpt::sf::IAttachment" 5 "GetSize"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::erpt::sf::IContext" 10 "CreateReportWithAttachments"
  :args ((in-raw (bytes #xc 4)))
  :buffers ((buf0 #x5) (buf1 #x5) (buf2 #x5))
  rc-ok)

(defipc-command "nn::erpt::sf::IContext" 13 "SubmitAttachmentWithLz4Compression"
  :buffers ((buf0 #x5) (buf1 #x5))
  :outs ((out-raw (bytes #x14 4)))
  (sysh-zero-out out-raw 20) rc-ok)

(defipc-command "nn::erpt::sf::IContext" 14 "CreateReportWithSpecifiedReprotId"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x5) (buf1 #x5) (buf2 #x5) (buf3 #x5))
  rc-ok)

(defipc-command "nn::erpt::sf::IContext" 20 "RegisterRunningApplet"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::erpt::sf::IContext" 21 "UnregisterRunningApplet"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::erpt::sf::IContext" 22 "UpdateAppletSuspendedDuration"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::erpt::sf::IContext" 30 "InvalidateForcedShutdownDetection"
  rc-ok)

(defipc-command "nn::erpt::sf::IContext" 40 "WaitForReportCreation"
  rc-ok)

(defipc-command "nn::erpt::sf::IManager" 2 "CleanupReports"
  rc-ok)

(defipc-command "nn::erpt::sf::IManager" 3 "DeleteReport"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::erpt::sf::IManager" 4 "GetStorageUsageStatistics"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x38 8)))
  (sysh-zero-out out-raw 56) rc-ok)

(defipc-command "nn::erpt::sf::IManager" 6 "GetAttachmentList_6"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::erpt::sf::IManager" 10 "GetReportSizeMax"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 #x40000) rc-ok)

(defipc-command "nn::erpt::sf::IReport" 0 "Open"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::erpt::sf::IReport" 1 "Read"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::erpt::sf::IReport" 2 "SetFlags"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-7* (wr32 in-raw)) rc-ok)

(defipc-command "nn::erpt::sf::IReport" 3 "GetFlags"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-7*) rc-ok)

(defipc-command "nn::erpt::sf::IReport" 4 "Close"
  rc-ok)

(defipc-command "nn::erpt::sf::IReport" 5 "GetSize"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

;;; ---- es (137 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::es::IActiveRightsContext" 1 "Cmd1"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 2 "Cmd2"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 3 "Cmd3"
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 4 "Cmd4"
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 6 "Cmd6"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 7 "Cmd7"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 8 "Cmd8"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 9 "Cmd9"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 10 "Cmd10"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 11 "Cmd11"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 12 "Cmd12"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 13 "Cmd13"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 14 "Cmd14"
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 15 "Cmd15"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 16 "Cmd16"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 17 "Cmd17"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 18 "Cmd18"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x6) (buf2 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysmisc-zero-buf buf2 buf2-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 19 "Cmd19"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 100 "Cmd100"
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 101 "Cmd101"
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 102 "Cmd102"
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 200 "Cmd200"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 201 "Cmd201"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 202 "Cmd202"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::es::IActiveRightsContext" 203 "Cmd203"
  :outs ((out-raw (bytes #x28 8)))
  (sysh-zero-out out-raw 40) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 210 "Cmd210"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::es::IActiveRightsContext" 211 "Cmd211"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 213 "Cmd213"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::es::IActiveRightsContext" 214 "Cmd214"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::es::IActiveRightsContext" 215 "Cmd215"
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 216 "Cmd216"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::es::IActiveRightsContext" 300 "Cmd300"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 900 "Cmd900"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 901 "Cmd901"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 1000 "Cmd1000"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::es::IActiveRightsContext" 1001 "Cmd1001"
  :buffers ((buf0 #x6) (buf1 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::IETicketService" 1 "ImportTicket"
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::es::IETicketService" 2 "ImportTicketCertificateSet"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::es::IETicketService" 3 "DeleteTicket"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::es::IETicketService" 5 "DeleteAllCommonTicket"
  rc-ok)

(defipc-command "nn::es::IETicketService" 6 "DeleteAllPersonalizedTicket"
  rc-ok)

(defipc-command "nn::es::IETicketService" 7 "DeleteAllPersonalizedTicketEx"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::es::IETicketService" 13 "ListMissingPersonalizedTicket"
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 14 "GetCommonTicketSize"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::IETicketService" 16 "GetCommonTicketData"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::IETicketService" 18 "OwnTicket"
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::IETicketService" 19 "GetTicketInfo"
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 20 "ListLightTicketInfo"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 22 "GetCommonTicketAndCertificateSize"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::es::IETicketService" 23 "GetCommonTicketAndCertificateData"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::es::IETicketService" 24 "ImportPrepurchaseRecord"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::es::IETicketService" 25 "DeletePrepurchaseRecord"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::es::IETicketService" 26 "DeleteAllPrepurchaseRecord"
  rc-ok)

(defipc-command "nn::es::IETicketService" 27 "CountPrepurchaseRecord"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 28 "ListPrepurchaseRecordRightsIds"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 29 "ListPrepurchaseRecordInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 30 "CountTicket"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 31 "ListTicketRightsIds"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 32 "CountPrepurchaseRecordEx"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 34 "GetEncryptedTicketSize"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::IETicketService" 35 "GetEncryptedTicketData"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::es::IETicketService" 37 "OwnTicket2"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6) (buf1 #x5) (buf2 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::IETicketService" 38 "OwnTicket3"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::IETicketService" 39 "DeleteAllInactivePersonalizedTicket"
  rc-ok)

(defipc-command "nn::es::IETicketService" 40 "DeletePrepurchaseRecordByNintendoAccountId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::es::IETicketService" 101 "Cmd101"
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::es::IETicketService" 102 "Cmd102"
  rc-ok)

(defipc-command "nn::es::IETicketService" 103 "Cmd103"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 104 "Cmd104"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 105 "Cmd105"
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::IETicketService" 201 "Cmd201"
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::es::IETicketService" 202 "Cmd202"
  rc-ok)

(defipc-command "nn::es::IETicketService" 203 "Cmd203"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 204 "Cmd204"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 501 "Cmd501"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6) (buf1 #x5) (buf2 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::IETicketService" 502 "Cmd502"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6) (buf1 #x5) (buf2 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::IETicketService" 503 "GetTitleKey_503"
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::es::IETicketService" 504 "Cmd504"
  rc-ok)

(defipc-command "nn::es::IETicketService" 508 "Cmd508"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::IETicketService" 509 "Cmd509"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::es::IETicketService" 510 "Cmd510"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 511 "Cmd511"
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1001 "Cmd1001"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::es::IETicketService" 1004 "Cmd1004"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1005 "Cmd1005"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1006 "Cmd1006"
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1007 "Cmd1007"
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1009 "Cmd1009"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::IETicketService" 1010 "Cmd1010"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::IETicketService" 1011 "Cmd1011"
  rc-ok)

(defipc-command "nn::es::IETicketService" 1012 "Cmd1012"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1013 "Cmd1013"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1014 "Cmd1014"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::es::IETicketService" 1015 "Cmd1015"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::es::IETicketService" 1017 "Cmd1017"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1018 "Cmd1018"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1019 "Cmd1019"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1020 "Cmd1020"
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1021 "Cmd1021"
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1022 "Cmd1022"
  :out-objects ((out-obj0 "nn::es::IActiveRightsContext"))
  (sysmisc-give out-obj0 "nn::es::IActiveRightsContext"))

(defipc-command "nn::es::IETicketService" 1023 "Cmd1023"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1024 "Cmd1024"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1025 "Cmd1025"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1026 "Cmd1026"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1027 "Cmd1027"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x5) (buf2 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1029 "Cmd1029"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x5) (buf2 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1030 "Cmd1030"
  :buffers ((buf0 #x6) (buf1 #x5) (buf2 #x5) (buf3 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1031 "Cmd1031"
  :buffers ((buf0 #x15) (buf1 #x6))
  :outs ((out-raw (bytes #x28 8)))
  (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 40) rc-ok)

(defipc-command "nn::es::IETicketService" 1032 "Cmd1032"
  :buffers ((buf0 #x5) (buf1 #x5) (buf2 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::IETicketService" 1033 "Cmd1033"
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1034 "Cmd1034"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::IETicketService" 1035 "Cmd1035"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x80 8)))
  (sysh-zero-out out-raw 128) rc-ok)

(defipc-command "nn::es::IETicketService" 1036 "Cmd1036"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1037 "Cmd1037"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x5) (buf2 #x5) (buf3 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1038 "Cmd1038"
  :buffers ((buf0 #x6) (buf1 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 1501 "Cmd1501"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::IETicketService" 1502 "Cmd1502"
  :buffers ((buf0 #x16) (buf1 #x15) (buf2 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::IETicketService" 1503 "Cmd1503"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::IETicketService" 1504 "Cmd1504"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::es::IETicketService" 1505 "Cmd1505"
  :outs ((out-raw (bytes #x28 8)))
  (sysh-zero-out out-raw 40) rc-ok)

(defipc-command "nn::es::IETicketService" 1506 "Cmd1506"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::es::IETicketService" 1601 "Cmd1601"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::es::IETicketService" 1602 "Cmd1602"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5) (buf1 #x5) (buf2 #x5))
  rc-ok)

(defipc-command "nn::es::IETicketService" 1603 "Cmd1603"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::IETicketService" 1604 "Cmd1604"
  :buffers ((buf0 #x16) (buf1 #x15))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::IETicketService" 1605 "Cmd1605"
  :buffers ((buf0 #x16) (buf1 #x15))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::IETicketService" 1606 "Cmd1606"
  rc-ok)

(defipc-command "nn::es::IETicketService" 2000 "CreateActiveRightsContext"
  :out-objects ((out-obj0 "nn::es::IActiveRightsContext"))
  (sysmisc-give out-obj0 "nn::es::IActiveRightsContext"))

(defipc-command "nn::es::IETicketService" 2001 "Cmd2001"
  :out-objects ((out-obj0 "nn::es::IActiveRightsContext"))
  (sysmisc-give out-obj0 "nn::es::IActiveRightsContext"))

(defipc-command "nn::es::IETicketService" 2100 "Cmd2100"
  :outs ((out-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::es::IActiveRightsContext") (out-obj1 "xspe::stub::IObject") (out-obj2 "xspe::stub::IObject") (out-obj3 "xspe::stub::IObject") (out-obj4 "xspe::stub::IObject") (out-obj5 "xspe::stub::IObject"))
  (sysh-zero-out out-raw 4) (si-seq (sysmisc-give out-obj0 "nn::es::IActiveRightsContext") (sysmisc-give out-obj1 "xspe::stub::IObject") (sysmisc-give out-obj2 "xspe::stub::IObject") (sysmisc-give out-obj3 "xspe::stub::IObject") (sysmisc-give out-obj4 "xspe::stub::IObject") (sysmisc-give out-obj5 "xspe::stub::IObject")))

(defipc-command "nn::es::IETicketService" 2501 "Cmd2501"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::es::IETicketService" 2502 "Cmd2502"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::es::IETicketService" 2601 "Cmd2601"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::es::IActiveRightsContext"))
  (sysmisc-give out-obj0 "nn::es::IActiveRightsContext"))

(defipc-command "nn::es::IETicketService" 3001 "Cmd3001"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::detail::IAsyncValue" 0 "Cmd0"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::es::detail::IAsyncValue" 1 "Cmd1"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::es::detail::IAsyncValue" 2 "Cmd2"
  rc-ok)

;;; ---- friends (94 commands) [UNVERIFIED] --------------------------------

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

;;; ---- fssrv (201 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::fssrv::sf::IDeviceOperator" 0 "IsSdCardInserted"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 1 "GetSdCardSpeedMode"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 2 "GetSdCardCid"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 3 "GetSdCardUserAreaSize"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 4 "GetSdCardProtectedAreaSize"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 5 "GetAndClearSdCardErrorInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x18 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 6 "GetSdCardHostControllerStatus"
  :outs ((out-raw (bytes #xc 4)))
  (sysh-zero-out out-raw 12) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 7 "SetSdCardActivationMode"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 8 "TryGetSdCardInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 100 "GetMmcCid"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 101 "GetMmcSpeedMode"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 110 "EraseMmc"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 111 "GetMmcPartitionSize"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 112 "GetMmcPatrolCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 113 "GetAndClearMmcErrorInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x18 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 114 "GetMmcExtendedCsd"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 115 "SuspendMmcPatrol"
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 116 "ResumeMmcPatrol"
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 117 "EraseMmcWithRange"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 118 "MarkBeforeEraseMmcPartitionUserData"
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 119 "CheckAfterEraseMmcPartitionUserData"
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 200 "IsGameCardInserted"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 201 "EraseGameCard"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 202 "GetGameCardHandle"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 203 "GetGameCardUpdatePartitionInfo"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 204 "FinalizeGameCardDriver"
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 205 "GetGameCardAttribute"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 206 "GetGameCardDeviceCertificate"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 207 "GetGameCardAsicInfo"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 208 "GetGameCardIdSet"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 209 "WriteToGameCardDirectly"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 210 "SetVerifyWriteEnalbleFlag"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 211 "GetGameCardImageHash"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 212 "GetGameCardDeviceIdForProdCard"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 213 "EraseAndWriteParamDirectly"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 214 "ReadParamDirectly"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 215 "ForceEraseGameCard"
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 216 "GetGameCardErrorInfo"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 217 "GetGameCardErrorReportInfo"
  :outs ((out-raw (bytes #x40 8)))
  (sysh-zero-out out-raw 64) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 218 "GetGameCardDeviceId"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 219 "ChallengeCardExistence"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6) (buf1 #x5) (buf2 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 220 "GetGameCardCompatibilityType"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 221 "GetGameCardAsicCertificate"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 222 "GetGameCardCardHeader"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 223 "SetGameCardSessionCreationDelay"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 224 "GetGameCardApplicationIdList"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x2 2)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 225 "RegisterGameCardConfigurationData"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 226 "GetGameCardDetailedErrorReportInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 300 "SetSpeedEmulationMode"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-8* (wr32 in-raw)) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 301 "GetSpeedEmulationMode"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-8*) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 302 "SetApplicationStorageSpeed"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 303 "SetGameCardClockRateForSpeedEmulation"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 304 "ClearGameCardClockRateForSpeedEmulation"
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 400 "SuspendSdmmcControl"
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 401 "ResumeSdmmcControl"
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 402 "GetSdmmcConnectionStatus"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 500 "SetDeviceSimulationEvent"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IDeviceOperator" 501 "ClearDeviceSimulationEvent"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFile" 6 "OperateRangeWithBuffer"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x46) (buf1 #x45))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 10 "OpenFileSystemWithId_10"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 769))
  :out-objects ((out-obj0 "nn::fssrv::sf::IFileSystem"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::IFileSystem"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 13 "InvalidateBisCache"
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 21 "DeleteSaveDataFileSystem"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 24 "RegisterSaveDataFileSystemAtomicDeletion"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 29 "IsInitializationMode"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 38 "DetachSdCard"
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 39 "ShutdownStorage"
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 40 "FixSaveDataCertificate"
  :args ((in-raw (bytes #xc8 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 57 "ReadSaveDataFileSystemExtraDataBySaveDataSpaceId"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 58 "ReadSaveDataFileSystemExtraData"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 59 "WriteSaveDataFileSystemExtraData"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 64 "OpenSaveDataInternalStorageFileSystem"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::fssrv::sf::IFileSystem"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::IFileSystem"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 65 "UpdateSaveDataMacForDebug"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 66 "WriteSaveDataFileSystemExtraDataWithMask"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 67 "FindSaveDataWithFilter"
  :args ((in-raw (bytes #x50 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 68 "OpenSaveDataInfoReaderWithFilter"
  :args ((in-raw (bytes #x50 8)))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataInfoReader"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataInfoReader"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 69 "ReadSaveDataFileSystemExtraDataBySaveDataAttribute"
  :args ((in-raw (bytes #x48 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 70 "WriteSaveDataFileSystemExtraDataWithMaskBySaveDataAttribute"
  :args ((in-raw (bytes #x48 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 80 "OpenSaveDataMetaFile"
  :args ((in-raw (bytes #x48 8)))
  :out-objects ((out-obj0 "nn::fssrv::sf::IFile"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::IFile"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 81 "OpenSaveDataTransferManager"
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataTransferManager"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataTransferManager"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 82 "OpenSaveDataTransferManagerVersion2"
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataTransferManagerWithDivision"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataTransferManagerWithDivision"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 84 "ListAccessibleSaveDataOwnerId"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 85 "OpenSaveDataTransferManagerForSaveDataRepair"
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 86 "OpenSaveDataMover"
  :args ((in-raw (bytes #x10 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataMover"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataMover"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 87 "OpenSaveDataTransferManagerForRepair"
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataTransferManagerForRepair"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataTransferManagerForRepair"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 88 "OpenSaveDataTransferManagerForSaveDataRepairWithPolicy"
  :args ((in-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 101 "OpenBaseFileSystem"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::fssrv::sf::IFileSystem"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::IFileSystem"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 102 "FormatBaseFileSystem"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 130 "OpenCustomStorageFileSystem"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::fssrv::sf::IFileSystem"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::IFileSystem"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 207 "OpenDataFileSystemByDataId"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::fssrv::sf::IFileSystem"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::IFileSystem"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 502 "OpenSdCardAwakenReadyEventNotifier"
  :out-objects ((out-obj0 "nn::fssrv::sf::IEventNotifier"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::IEventNotifier"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 503 "OpenGameCardAwakenReadyEventNotifier"
  :out-objects ((out-obj0 "nn::fssrv::sf::IEventNotifier"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::IEventNotifier"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 511 "NotifySystemDataUpdateEvent"
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 520 "SimulateDeviceDetectionEvent"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 601 "QuerySaveDataTotalSize"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 602 "VerifySaveDataFileSystem"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 603 "CorruptSaveDataFileSystem"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 604 "CreatePaddingFile"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 605 "DeleteAllPaddingFiles"
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 606 "GetRightsId"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 607 "RegisterExternalKey"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 608 "UnregisterAllExternalKey"
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 610 "GetRightsIdAndKeyGenerationByPath"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x19 u8 769))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 611 "SetCurrentPosixTimeWithTimeDifference"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 612 "GetFreeSpaceSizeForSaveData"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 #x400000000) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 613 "VerifySaveDataFileSystemBySaveDataSpaceId"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 614 "CorruptSaveDataFileSystemBySaveDataSpaceId"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 615 "QuerySaveDataInternalStorageTotalSize"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 616 "GetSaveDataCommitId"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 617 "UnregisterExternalKey"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 618 "GetProgramId"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x19 u8 769))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 651 "RegisterCpDeviceUniqueKey"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 660 "GetProcessEnvironmentSource"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x19 u8 769))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 700 "OpenAccessFailureDetectionEventNotifier"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::fssrv::sf::IEventNotifier"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::IEventNotifier"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 701 "GetAccessFailureDetectionEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 702 "IsAccessFailureDetected"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 710 "ResolveAccessFailure"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 720 "AbandonAccessFailure"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 810 "RegisterProgramIndexMapInfo"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 820 "GetContentStorageInfoIndex"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1001 "SetSaveDataSize"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1002 "SetSaveDataRootPath"
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1016 "FlushAccessLogOnSdCard"
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1017 "OutputApplicationInfoAccessLog"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1018 "SetDebugOption"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1019 "UnsetDebugOption"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1020 "OpenMemoryStressor"
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1101 "OverrideSaveDataTransferKeyForTest"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1110 "CorruptSaveDataFileSystemByOffset"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1300 "OpenBisWiper"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::fssrv::sf::IWiper"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::IWiper"))

(defipc-command "nn::fssrv::sf::IFileSystemProxy" 1400 "NotifyErrorContextServiceReady"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataChunkExporter" 0 "Pull"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataChunkExporter" 16 "GetRestRawDataSize"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataChunkImporter" 0 "Push"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataChunkIterator" 0 "Next"
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataChunkIterator" 1 "IsEnd"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataChunkIterator" 16 "GetId"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 0 "SetDivisionCount"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 1 "ReadSaveDataExtraData"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 16 "OpenSaveDataDiffChunkIterator"
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataChunkIterator"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataChunkIterator"))

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 48 "OpenSaveDataChunkExporter"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataChunkExporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataChunkExporter"))

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 66 "CancelExport"
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 67 "SuspendExport"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 71 "GetInitialDataMac"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 72 "FinalizeExport"
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 73 "GetInitialDataMacKeyGeneration"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 74 "GetKeySeed_74"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 75 "GetLocalKeySeedPackage"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 80 "GetImportInitialDataAad"
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 81 "SetExportInitialDataAad"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionExporter" 96 "GetReportInfo"
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionImporter" 0 "ReadSaveDataExtraData"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionImporter" 16 "OpenSaveDataDiffChunkIterator"
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataChunkIterator"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataChunkIterator"))

(defipc-command "nn::fssrv::sf::ISaveDataDivisionImporter" 32 "InitializeImport"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionImporter" 33 "FinalizeImport"
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionImporter" 34 "CancelImport"
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionImporter" 35 "GetImportContext"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionImporter" 36 "SuspendImport"
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionImporter" 37 "FinalizeImportWithoutSwap"
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionImporter" 48 "OpenSaveDataChunkImporter"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataChunkImporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataChunkImporter"))

(defipc-command "nn::fssrv::sf::ISaveDataDivisionImporter" 64 "GetImportInitialDataAad"
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataDivisionImporter" 80 "GetReportInfo"
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataExporter" 0 "GetSaveDataInfo"
  :buffers ((buf0 #x1a u8 96))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataExporter" 1 "GetRestSize"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataExporter" 16 "Pull"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataExporter" 17 "PullInitialData"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataImporter" 0 "GetSaveDataInfo"
  :buffers ((buf0 #x1a u8 96))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataImporter" 1 "GetRestSize"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataImporter" 16 "Push"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataImporter" 17 "Finalize"
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataMover" 8 "Register"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataMover" 16 "Process"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataMover" 18 "Cancel"
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataTransferManager" 0 "GetChallenge"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataTransferManager" 16 "SetToken"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataTransferManager" 32 "OpenSaveDataExporter"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataExporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataExporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManager" 64 "OpenSaveDataImporter"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataImporter"))
  (sysh-zero-out out-raw 8) (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataImporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerForRepair" 80 "OpenSaveDataExporter"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataDivisionExporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataDivisionExporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerForRepair" 90 "OpenSaveDataImporter"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataDivisionImporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataDivisionImporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair" 0 "GetChallenge"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair" 16 "SetKeyPackage"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair" 80 "OpenSaveDataExporterAndGetEncryptedKey"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataDivisionExporter"))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataDivisionExporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair" 81 "PrepareOpenSaveDataImporter"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair" 90 "OpenSaveDataImporter"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataDivisionImporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataDivisionImporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair" 91 "OpenSaveDataImporter2"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataDivisionImporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataDivisionImporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair" 100 "OpenSaveDataExporterWithKey"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataDivisionExporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataDivisionExporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerForSaveDataRepair" 110 "OpenSaveDataImporterWithKey"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataDivisionImporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataDivisionImporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 0 "GetChallenge"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 8 "SetMode"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 9 "SetAttribute"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 16 "SetKeySeedPackage"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 17 "SetLocalKeySeedPackage"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 32 "OpenSaveDataExporter"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataDivisionExporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataDivisionExporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 33 "OpenSaveDataExporterForDiffExport"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataDivisionExporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataDivisionExporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 34 "OpenSaveDataExporterByContext"
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataDivisionExporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataDivisionExporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 63 "OpenSaveDataImporter"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x19 u8 512) (buf1 #x5))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataDivisionImporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataDivisionImporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 68 "OpenSaveDataImporterByContext"
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "nn::fssrv::sf::ISaveDataDivisionImporter"))
  (sysmisc-give out-obj0 "nn::fssrv::sf::ISaveDataDivisionImporter"))

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 69 "CancelSuspendingImport"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 70 "CancelSuspendingImportByAttribute"
  :args ((in-raw (bytes #x40 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::ISaveDataTransferManagerWithDivision" 80 "SwapSecondary"
  :args ((in-raw (bytes #x50 8)))
  rc-ok)

(defipc-command "nn::fssrv::sf::IWiper" 0 "Startup"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::fssrv::sf::IWiper" 16 "Process_2"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

;;; ---- gpio (26 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::gpio::IManager" 0 "OpenSessionForDevDeprecated"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::gpio::IPadSession"))
  (sysmisc-give out-obj0 "nn::gpio::IPadSession"))

(defipc-command "nn::gpio::IManager" 1 "OpenSessionDeprecated"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::gpio::IPadSession"))
  (sysmisc-give out-obj0 "nn::gpio::IPadSession"))

(defipc-command "nn::gpio::IManager" 2 "OpenSessionForTestDeprecated"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::gpio::IPadSession"))
  (sysmisc-give out-obj0 "nn::gpio::IPadSession"))

(defipc-command "nn::gpio::IManager" 6 "SetWakePinDebugMode"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::gpio::IManager" 7 "OpenSession"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::gpio::IPadSession"))
  (sysmisc-give out-obj0 "nn::gpio::IPadSession"))

(defipc-command "nn::gpio::IManager" 8 "IsWakeEventActive"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::gpio::IManager" 9 "SetWakeEventActiveFlagSetForDebug"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::gpio::IManager" 10 "DumpStateForDebug"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::gpio::IPadSession" 0 "SetDirectionDeprecated"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-gpio-dir* (wr32 in-raw)) rc-ok)

(defipc-command "nn::gpio::IPadSession" 1 "GetDirection"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-gpio-dir*) rc-ok)

(defipc-command "nn::gpio::IPadSession" 2 "SetInterruptMode"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-12* (wr32 in-raw)) rc-ok)

(defipc-command "nn::gpio::IPadSession" 3 "GetInterruptMode"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-12*) rc-ok)

(defipc-command "nn::gpio::IPadSession" 4 "SetInterruptEnable"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-11* (wr8 in-raw)) rc-ok)

(defipc-command "nn::gpio::IPadSession" 5 "GetInterruptEnable"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-11*) rc-ok)

(defipc-command "nn::gpio::IPadSession" 8 "SetValue"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-13* (wr32 in-raw)) rc-ok)

(defipc-command "nn::gpio::IPadSession" 9 "GetValue"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-13*) rc-ok)

(defipc-command "nn::gpio::IPadSession" 10 "BindInterrupt"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::gpio::IPadSession" 11 "UnbindInterrupt"
  rc-ok)

(defipc-command "nn::gpio::IPadSession" 12 "SetDebounceEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-9* (wr8 in-raw)) rc-ok)

(defipc-command "nn::gpio::IPadSession" 13 "GetDebounceEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-9*) rc-ok)

(defipc-command "nn::gpio::IPadSession" 14 "SetDebounceTime"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-10* (wr32 in-raw)) rc-ok)

(defipc-command "nn::gpio::IPadSession" 15 "GetDebounceTime"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-10*) rc-ok)

(defipc-command "nn::gpio::IPadSession" 16 "SetValueForSleepState"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::gpio::IPadSession" 17 "GetMaxDebounceTime"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 255) rc-ok)

(defipc-command "nn::gpio::IPadSession" 18 "SetDirectionInput"
  (setq *si-gpio-dir* 0) rc-ok)

(defipc-command "nn::gpio::IPadSession" 19 "SetDirectionOutput"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-gpio-dir* 1) rc-ok)

;;; ---- grcsrv (13 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::grcsrv::IContinuousRecorder" 5 "Cmd5"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::grcsrv::IGameMovieTrimmer" 21 "Cmd21"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x45))
  rc-ok)

(defipc-command "nn::grcsrv::IGrcService" 110 "Cmd110"
  :args ((in-raw (bytes #x20 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::grcsrv::IMovieWriter"))
  (sysmisc-give out-obj0 "nn::grcsrv::IMovieWriter"))

(defipc-command "nn::grcsrv::IMovieWriter" 0 "Cmd0"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::grcsrv::IMovieWriter" 10 "Cmd10"
  rc-ok)

(defipc-command "nn::grcsrv::IMovieWriter" 20 "Cmd20"
  rc-ok)

(defipc-command "nn::grcsrv::IMovieWriter" 100 "Cmd100"
  :args ((in-raw (bytes #x80 8)))
  rc-ok)

(defipc-command "nn::grcsrv::IMovieWriter" 110 "Cmd110"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::grcsrv::IMovieWriter" 120 "Cmd120"
  rc-ok)

(defipc-command "nn::grcsrv::IMovieWriter" 130 "Cmd130"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::grcsrv::IRemoteVideoTransfer" 1 "Initialize"
  rc-ok)

(defipc-command "nn::grcsrv::IRemoteVideoTransfer" 2 "Transfer"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::grcsrv::IRemoteVideoTransfer" 3 "Cmd3"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

;;; ---- hid (215 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::hid::IHidDebugServer" 0 "DeactivateDebugPad"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 1 "SetDebugPadAutoPilotState"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 2 "UnsetDebugPadAutoPilotState"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 10 "DeactivateTouchScreen"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 11 "SetTouchScreenAutoPilotState"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 12 "UnsetTouchScreenAutoPilotState"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 13 "GetTouchScreenConfiguration"
  :args ((pid pid))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 14 "ProcessTouchScreenAutoTune"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 15 "ForceStopTouchScreenManagement"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 16 "ForceRestartTouchScreenManagement"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 17 "IsTouchScreenManaged"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 18 "SetTouchScreenAutoPilotStateWithAruid"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 20 "DeactivateMouse"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 21 "SetMouseAutoPilotState"
  :args ((in-raw (bytes #x1c 4)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 22 "UnsetMouseAutoPilotState"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 23 "AddMouseSideWheelDelta"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 25 "SetDebugMouseAutoPilotState"
  :args ((in-raw (bytes #x1c 4)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 26 "UnsetDebugMouseAutoPilotState"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 30 "DeactivateKeyboard"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 31 "SetKeyboardAutoPilotState"
  :args ((in-raw (bytes #x28 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 32 "UnsetKeyboardAutoPilotState"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 50 "DeactivateXpad"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 60 "ClearNpadSystemCommonPolicy"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 61 "DeactivateNpad_2"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 62 "ForceDisconnectNpad"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 91 "DeactivateGesture"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 110 "DeactivateHomeButton"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 111 "SetHomeButtonAutoPilotState"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 112 "UnsetHomeButtonAutoPilotState"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 120 "DeactivateSleepButton"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 121 "SetSleepButtonAutoPilotState"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 122 "UnsetSleepButtonAutoPilotState"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 130 "DeactivateCaptureButton"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 131 "SetCaptureButtonAutoPilotState"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 132 "UnsetCaptureButtonAutoPilotState"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 133 "SetShiftAccelerometerCalibrationValue"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 134 "GetShiftAccelerometerCalibrationValue"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 135 "SetShiftGyroscopeCalibrationValue"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 136 "GetShiftGyroscopeCalibrationValue"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 137 "SetSixAxisSensorMode"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 140 "DeactivateConsoleSixAxisSensor"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 141 "GetConsoleSixAxisSensorSamplingFrequency"
  :args ((pid pid))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 142 "DeactivateSevenSixAxisSensor"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 143 "GetConsoleSixAxisSensorCountStates"
  :args ((pid pid))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 144 "GetAccelerometerFsr"
  :args ((pid pid))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 145 "SetAccelerometerFsr"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 146 "GetAccelerometerOdr"
  :args ((pid pid))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 147 "SetAccelerometerOdr"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 148 "GetGyroscopeFsr"
  :args ((pid pid))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 149 "SetGyroscopeFsr"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 150 "GetGyroscopeOdr"
  :args ((pid pid))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 151 "SetGyroscopeOdr"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 152 "GetWhoAmI"
  :args ((pid pid))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 160 "Cmd160"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 161 "Cmd161"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 162 "Cmd162"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 170 "Cmd170"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 171 "Cmd171"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 172 "Cmd172"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 201 "ActivateFirmwareUpdate"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 202 "DeactivateFirmwareUpdate"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 203 "StartFirmwareUpdate"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 204 "GetFirmwareUpdateStage"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 205 "GetFirmwareVersion"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 206 "GetDestinationFirmwareVersion"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 207 "DiscardFirmwareInfoCacheForRevert"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 208 "StartFirmwareUpdateForRevert"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 209 "GetAvailableFirmwareVersionForRevert"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 210 "IsFirmwareUpdatingDevice"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 211 "StartFirmwareUpdateIndividual"
  :args ((in-raw (bytes #x18 8)))
  :handles ((handle0 copy))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 212 "GetDetailFirmwareVersion"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 213 "GetFirmwareVersionStringForDevMenu"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1d 1)))
  (sysh-zero-out out-raw 29) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 214 "GetDestinationFirmwareVersionStringForDevMenu"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1d 1)))
  (sysh-zero-out out-raw 29) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 215 "SetUsbFirmwareForceUpdateEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 216 "SetAllKuinaDevicesToFirmwareUpdateMode"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 217 "StartFirmwareUpdateFromImageSet"
  :args ((in-raw (bytes #x10 8)))
  :handles ((handle0 copy))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 221 "UpdateControllerColor"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 222 "ConnectUsbPadsAsync"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 223 "DisconnectUsbPadsAsync"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 224 "UpdateDesignInfo"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 225 "GetUniquePadDriverState"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 226 "GetSixAxisSensorDriverStates"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 227 "GetRxPacketHistory"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 228 "AcquireOperationEventHandle"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::hid::IHidDebugServer" 229 "ReadSerialFlash"
  :args ((in-raw (bytes #x18 8)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 230 "WriteSerialFlash"
  :args ((in-raw (bytes #x20 8)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 231 "GetOperationResult"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 232 "EnableShipmentMode"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 233 "ClearPairingInfo"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 234 "GetUniquePadDeviceTypeSetInternal"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 235 "EnableAnalogStickPower"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 236 "RequestKuinaUartClockCal"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 237 "GetKuinaUartClockCal"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 238 "SetKuinaUartClockTrim"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 239 "KuinaLoopbackTest"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 240 "RequestBatteryVoltage"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 241 "GetBatteryVoltage"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 242 "GetUniquePadPowerInfo"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #xc 4)))
  (sysh-zero-out out-raw 12) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 243 "RebootUniquePad"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 244 "RequestKuinaFirmwareVersion"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 245 "GetKuinaFirmwareVersion"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 246 "GetVidPid"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 247 "GetAnalogStickCalibrationValue"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #xc 4)))
  (sysh-zero-out out-raw 12) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 248 "GetUniquePadIdsFull"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 249 "ConnectUniquePad"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 250 "IsVirtual"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 251 "GetAnalogStickModuleParam"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x24 4)))
  (sysh-zero-out out-raw 36) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 252 "Cmd252"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 253 "ClearStorageForShipment"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 254 "Cmd254"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 255 "Cmd255"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 256 "Cmd256"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 261 "UpdateDesignInfo12"
  :args ((in-raw (bytes #x40 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 266 "GetUniquePadButtonCount"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 267 "SetAnalogStickCalibration"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 268 "ResetAnalogStickCalibration"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 323 "UnsetAllAutoPilotVirtualPadState"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 324 "AttachHdlsWorkBuffer"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 325 "ReleaseHdlsWorkBuffer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 326 "DumpHdlsNpadAssignmentState"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 327 "DumpHdlsStates"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 328 "ApplyHdlsNpadAssignmentState"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 329 "ApplyHdlsStateList"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 330 "AttachHdlsVirtualDevice"
  :args ((in-raw (bytes #x14 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 331 "DetachHdlsVirtualDevice"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 332 "SetHdlsState"
  :args ((in-raw (bytes #x48 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 350 "AddRegisteredDevice"
  :args ((in-raw (bytes #x58 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 400 "DisableExternalMcuOnNxDevice"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 401 "DisableRailDeviceFiltering"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 402 "EnableWiredPairing"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 403 "EnableShipmentModeAutoClear"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 404 "SetRailEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 500 "SetFactoryInt"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 501 "IsFactoryBootEnabled"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 550 "SetAnalogStickModelDataTemporarily"
  :args ((in-raw (bytes #x38 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 551 "GetAnalogStickModelData"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x2a 2)))
  (sysh-zero-out out-raw 42) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 552 "ResetAnalogStickModelData"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 600 "ConvertPadState"
  :args ((in-raw (bytes #x28 8)))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 601 "IsButtonConfigSupported"
  :args ((in-raw (bytes #x6 2)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 602 "IsButtonConfigEmbeddedSupported"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 603 "DeleteButtonConfig"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 604 "DeleteButtonConfigEmbedded"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 605 "SetButtonConfigEnabled"
  :args ((in-raw (bytes #x7 1)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 606 "SetButtonConfigEmbeddedEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-14* (wr8 in-raw)) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 607 "IsButtonConfigEnabled"
  :args ((in-raw (bytes #x6 2)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 608 "IsButtonConfigEmbeddedEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-14*) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 609 "SetButtonConfigEmbedded"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 610 "SetButtonConfigFull"
  :args ((in-raw (bytes #x6 2)))
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 611 "SetButtonConfigLeft"
  :args ((in-raw (bytes #x6 2)))
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 612 "SetButtonConfigRight"
  :args ((in-raw (bytes #x6 2)))
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 613 "GetButtonConfigEmbedded"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 614 "GetButtonConfigFull"
  :args ((in-raw (bytes #x6 2)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 615 "GetButtonConfigLeft"
  :args ((in-raw (bytes #x6 2)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 616 "GetButtonConfigRight"
  :args ((in-raw (bytes #x6 2)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 617 "Cmd617"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 618 "Cmd618"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 619 "Cmd619"
  :args ((in-raw (bytes #x11 1)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 620 "Cmd620"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 621 "Cmd621"
  :args ((in-raw (bytes #x40 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 622 "Cmd622"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 650 "AddButtonPlayData"
  :args ((in-raw (bytes #x70 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 651 "StartButtonPlayData"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 652 "StopButtonPlayData"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 700 "GetRailAttachEventCount"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 2000 "DeactivateDigitizer"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 2001 "SetDigitizerAutoPilotState"
  :args ((in-raw (bytes #x44 4)))
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 2002 "UnsetDigitizerAutoPilotState"
  rc-ok)

(defipc-command "nn::hid::IHidDebugServer" 3000 "ReloadFirmwareDebugSettings"
  rc-ok)

(defipc-command "nn::hid::IHidServer" 22 "AddMouseWheelDelta"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 26 "ActivateDebugMouse"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 41 "ReleaseXpadIdEventHandle"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 84 "EnableSixAxisSensorUnalteredPassthrough"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 85 "IsSixAxisSensorUnalteredPassthroughEnabled"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidServer" 86 "StoreSixAxisSensorCalibrationParameter"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 87 "LoadSixAxisSensorCalibrationParameter"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::hid::IHidServer" 88 "GetSixAxisSensorIcInformation"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::hid::IHidServer" 89 "ResetIsSixAxisSensorDeviceNewlyAssigned"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 92 "SetGestureOutputRanges"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 137 "SetNpadGcAnalogStick8bitRawValue"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 138 "SetSceneIdForPrivateApp"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  (setq *si-kv-15* (wr64 in-raw)) rc-ok)

(defipc-command "nn::hid::IHidServer" 139 "GetSceneIdForPrivateApp"
  :args ((pid pid))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *si-kv-15*) rc-ok)

(defipc-command "nn::hid::IHidServer" 213 "SendVibrationValueInMode"
  :args ((pid pid) (in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 220 "IsOunceVibrationDeviceMounted"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidServer" 311 "ForceActivateConsoleSixAxisSensor"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 312 "ForceDeactivateConsoleSixAxisSensor"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 320 "EnableNpadImu"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 321 "DisableNpadImu"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 401 "EnableUsbFullKeyController"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 402 "IsUsbFullKeyControllerConnected"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidServer" 403 "HasBattery"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidServer" 404 "HasLeftRightBattery"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::hid::IHidServer" 405 "GetNpadInterfaceType"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::hid::IHidServer" 406 "GetNpadLeftRightInterfaceType"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::hid::IHidServer" 407 "GetNpadOfHighestBatteryLevel"
  :args ((pid pid))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hid::IHidServer" 550 "GetGlGrButtonConfigState"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::hid::IHidServer" 1005 "EnableNxTouchScreenEmulationForTouchEnter"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 2000 "ActivateDigitizer"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3000 "GetDebugPadGenericPadMap"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::hid::IHidServer" 3001 "SetDebugPadGenericPadMap"
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3002 "ResetDebugPadGenericPadMap"
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3003 "GetDebugPadKeyboardMap"
  :outs ((out-raw (bytes #x38 8)))
  (sysh-zero-out out-raw 56) rc-ok)

(defipc-command "nn::hid::IHidServer" 3004 "SetDebugPadKeyboardMap"
  :args ((in-raw (bytes #x38 8)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3005 "ResetDebugPadKeyboardMap"
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3006 "GetFullKeyGenericPadMap"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::hid::IHidServer" 3007 "SetFullKeyGenericPadMap"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3008 "ResetFullKeyGenericPadMap"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3009 "GetFullKeyKeyboardMap"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x40 8)))
  (sysh-zero-out out-raw 64) rc-ok)

(defipc-command "nn::hid::IHidServer" 3010 "SetFullKeyKeyboardMap"
  :args ((in-raw (bytes #x44 4)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3011 "ResetFullKeyKeyboardMap"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3012 "GetDebugPadGenericPadMap_3012"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::hid::IHidServer" 3013 "SetDebugPadGenericPadMap_3013"
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3014 "GetDebugPadKeyboardMap_3014"
  :outs ((out-raw (bytes #x68 8)))
  (sysh-zero-out out-raw 104) rc-ok)

(defipc-command "nn::hid::IHidServer" 3015 "SetDebugPadKeyboardMap_3015"
  :args ((in-raw (bytes #x68 8)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3142 "RestrictNmousePointer"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hid::IHidServer" 3143 "Cmd3143"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

;;; ---- lm (3 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::lm::ILogger" 1 "SetDestination"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-lm-dest* (wr32 in-raw)) rc-ok)

(defipc-command "nn::lm::ILogger" 2 "TransmitHashedLog"
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::lm::ILogger" 3 "DevNotify"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x21))
  rc-ok)

;;; ---- lp2p (28 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::lp2p::detail::ISfService" 0 "Initialize_4"
  rc-ok)

(defipc-command "nn::lp2p::detail::ISfService" 512 "Scan_2"
  :buffers ((buf0 #x19 u8 769) (buf1 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::lp2p::detail::ISfService" 768 "CreateGroup"
  :buffers ((buf0 #x31))
  rc-ok)

(defipc-command "nn::lp2p::detail::ISfService" 776 "DestroyGroup"
  rc-ok)

(defipc-command "nn::lp2p::detail::ISfService" 784 "SetAdvertiseData"
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::lp2p::detail::ISfService" 1536 "SendToOtherGroup"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::lp2p::detail::ISfService" 1544 "RecvFromOtherGroup"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x14 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 20) rc-ok)

(defipc-command "nn::lp2p::detail::ISfService" 1552 "AddAcceptableGroupId"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::lp2p::detail::ISfService" 1560 "ClearAcceptableGroupId"
  rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceCreator" 0 "CreateNetworkService"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::lp2p::detail::ISfService"))
  (sysmisc-give out-obj0 "nn::lp2p::detail::ISfService"))

(defipc-command "nn::lp2p::detail::ISfServiceCreator" 8 "CreateNetworkServiceMonitor"
  :args ((pid pid))
  :out-objects ((out-obj0 "nn::lp2p::detail::ISfServiceMonitor"))
  (sysmisc-give out-obj0 "nn::lp2p::detail::ISfServiceMonitor"))

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 0 "Initialize_5"
  rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 256 "AttachNetworkInterfaceStateChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 264 "GetNetworkInterfaceLastError"
  rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 272 "GetRole"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 280 "GetAdvertiseData"
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 281 "GetAdvertiseData2"
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 288 "GetGroupInfo"
  :buffers ((buf0 #x32))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 296 "GetGroupInfo2"
  :buffers ((buf0 #x32) (buf1 #x31))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 304 "GetGroupOwner"
  :outs ((out-raw (bytes #x80 8)))
  (sysh-zero-out out-raw 128) rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 312 "GetIpConfig"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 320 "GetLinkLevel"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 328 "AttachJoinEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::lp2p::detail::ISfServiceMonitor" 336 "GetMembers"
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::lp2p::monitor::detail::ISfMonitorService" 0 "Initialize_6"
  rc-ok)

(defipc-command "nn::lp2p::monitor::detail::ISfMonitorService" 288 "GetGroupInfo"
  :buffers ((buf0 #x32))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lp2p::monitor::detail::ISfMonitorService" 320 "GetLinkLevel"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::lp2p::monitor::detail::ISfMonitorServiceCreator" 0 "CreateMonitorService"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::lp2p::monitor::detail::ISfMonitorService"))
  (sysmisc-give out-obj0 "nn::lp2p::monitor::detail::ISfMonitorService"))

;;; ---- migratio (101 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::migration::detail::IAsyncContext" 0 "GetSystemEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::migration::detail::IAsyncContext" 1 "Cancel"
  rc-ok)

(defipc-command "nn::migration::detail::IAsyncContext" 2 "HasDone"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::migration::detail::IAsyncContext" 3 "GetResult"
  rc-ok)

(defipc-command "nn::migration::savedata::IClient" 0 "GetClientProfile"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::migration::savedata::IClient" 100 "GetConnectionRequirement"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::migration::savedata::IClient" 200 "ScanServersAsync"
  :out-objects ((out-obj0 "nn::migration::user::IServer"))
  (sysmisc-give out-obj0 "nn::migration::user::IServer"))

(defipc-command "nn::migration::savedata::IClient" 201 "ListServers"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::migration::savedata::IClient" 210 "ConnectByServerIdAsync"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::savedata::IClient" 220 "AcceptAsync"
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::savedata::IClient" 300 "GetStorageShortfall"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::migration::savedata::IClient" 301 "GetTotalTransferInfo"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::savedata::IClient" 302 "GetImmigrantUid"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::savedata::IClient" 303 "GetApplicationId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::migration::savedata::IClient" 304 "ListApplicationIds"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::migration::savedata::IClient" 310 "GetCurrentTransferInfo"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::savedata::IClient" 320 "TransferNextAsync"
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::savedata::IClient" 350 "SuspendAsync"
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::savedata::IClient" 400 "CompleteAsync"
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::savedata::IClient" 996 "DebugTryGetState"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::migration::savedata::IClient" 997 "DebugSynchronizeStateInFinalization"
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::savedata::IClient" 998 "DebugSynchronizeStateInFinalization_998"
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::savedata::IClient" 999 "DebugSynchronizeStateFinalizedAsync"
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::savedata::IServer" 0 "GetUid"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::savedata::IServer" 2 "GetServerProfile"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::migration::savedata::IServer" 3 "ListApplicationIds"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::migration::savedata::IServer" 100 "PrepareAsync"
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::savedata::IServer" 101 "GetConnectionRequirement"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::migration::savedata::IServer" 200 "WaitConnectionAsync"
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::savedata::IServer" 201 "GetClientProfile"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::migration::savedata::IServer" 210 "WaitAcceptanceAsync"
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::savedata::IServer" 300 "ProcessTransferAsync"
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::savedata::IServer" 400 "CompleteAsync"
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::savedata::IServer" 998 "DebugTryGetState"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::migration::savedata::IServer" 999 "DebugWaitStateSynchronizationFinalizedAsync"
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::user::IClient" 0 "GetClientProfile"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::migration::user::IClient" 10 "CreateLoginSession"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::user::IClient" 11 "GetNetworkServiceAccountId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::migration::user::IClient" 12 "GetUserNickname"
  :outs ((out-raw (bytes #x21 1)))
  (sysh-zero-out out-raw 33) rc-ok)

(defipc-command "nn::migration::user::IClient" 13 "GetUserProfileImage"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::migration::user::IClient" 100 "PrepareAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::migration::user::IClient" 101 "GetConnectionRequirement"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::migration::user::IClient" 102 "Cmd102"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::migration::user::IClient" 200 "ScanServersAsync"
  :out-objects ((out-obj0 "nn::migration::user::IServer"))
  (sysmisc-give out-obj0 "nn::migration::user::IServer"))

(defipc-command "nn::migration::user::IClient" 201 "ListServers"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::migration::user::IClient" 210 "ConnectByServerIdAsync"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::migration::user::IServer"))
  (sysmisc-give out-obj0 "nn::migration::user::IServer"))

(defipc-command "nn::migration::user::IClient" 300 "GetStorageShortfall"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::migration::user::IClient" 301 "GetTotalTransferInfo"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::user::IClient" 302 "GetImmigrantUid"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::user::IClient" 310 "GetCurrentTransferInfo"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::user::IClient" 311 "GetCurrentRelatedApplications"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::migration::user::IClient" 320 "TransferNextAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::migration::user::IClient" 350 "SuspendAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::migration::user::IClient" 400 "CompleteAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::migration::user::IClient" 500 "Abort"
  rc-ok)

(defipc-command "nn::migration::user::IClient" 999 "DebugSynchronizeStateInFinalizationAsync"
  :out-objects ((out-obj0 "nn::nfp::detail::IDebug"))
  (sysmisc-give out-obj0 "nn::nfp::detail::IDebug"))

(defipc-command "nn::migration::user::IServer" 0 "GetUid"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::user::IServer" 1 "GetServerProfile"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::migration::user::IServer" 100 "PrepareAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::migration::user::IServer" 101 "GetConnectionRequirement"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::migration::user::IServer" 102 "Cmd102"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::migration::user::IServer" 200 "WaitConnectionAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::migration::user::IServer" 201 "GetClientProfile"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::migration::user::IServer" 202 "AcceptConnectionAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::migration::user::IServer" 203 "DeclineConnectionAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::migration::user::IServer" 300 "ProcessTransferAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::migration::user::IServer" 400 "CompleteAsync"
  :out-objects ((out-obj0 "nn::account::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::account::detail::IAsyncContext"))

(defipc-command "nn::migration::user::IServer" 500 "Abort"
  rc-ok)

(defipc-command "nn::migration::user::IService" 0 "Cmd0"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::migration::user::IService" 1 "Cmd1"
  rc-ok)

(defipc-command "nn::migration::user::IService" 2 "Cmd2"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::migration::user::IService" 11 "Cmd11"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::user::IService" 100 "CreateUserMigrationServer"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x19 u8 769))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::migration::user::IServer"))
  (sysmisc-give out-obj0 "nn::migration::user::IServer"))

(defipc-command "nn::migration::user::IService" 101 "ResumeUserMigrationServer"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::migration::user::IServer"))
  (sysmisc-give out-obj0 "nn::migration::user::IServer"))

(defipc-command "nn::migration::user::IService" 200 "CreateUserMigrationClient"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x19 u8 769))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::migration::user::IClient"))
  (sysmisc-give out-obj0 "nn::migration::user::IClient"))

(defipc-command "nn::migration::user::IService" 201 "ResumeUserMigrationClient"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::migration::user::IClient"))
  (sysmisc-give out-obj0 "nn::migration::user::IClient"))

(defipc-command "nn::migration::user::IService" 1010 "TryGetLastSaveDataMigrationInfo"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::user::IService" 1100 "CreateSaveDataMigrationServer"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x19 u8 769) (buf1 #x5))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::migration::savedata::IServer"))
  (sysmisc-give out-obj0 "nn::migration::savedata::IServer"))

(defipc-command "nn::migration::user::IService" 1101 "TryGetLastSaveDataMigrationInfo_1101"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::migration::savedata::IServer"))
  (sysmisc-give out-obj0 "nn::migration::savedata::IServer"))

(defipc-command "nn::migration::user::IService" 1110 "Cmd1110"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x19 u8 769) (buf1 #x5))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::migration::savedata::IServer"))
  (sysmisc-give out-obj0 "nn::migration::savedata::IServer"))

(defipc-command "nn::migration::user::IService" 1200 "CreateSaveDataMigrationClient"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x19 u8 769))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::migration::savedata::IClient"))
  (sysmisc-give out-obj0 "nn::migration::savedata::IClient"))

(defipc-command "nn::migration::user::IService" 1201 "ResumeSaveDataMigrationClient"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::migration::savedata::IClient"))
  (sysmisc-give out-obj0 "nn::migration::savedata::IClient"))

(defipc-command "nn::migration::user::IService" 2001 "Cmd2xxx"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::user::IService" 2010 "Cmd2xxx_2010"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::user::IService" 2100 "Cmd2xxx_2100"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x19 u8 769))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::migration::user::IService" 2110 "Cmd2xxx_2110"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::migration::user::IService" 2200 "Cmd2xxx_2200"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x19 u8 769))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::migration::user::IService" 2210 "Cmd2xxx_2210"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::migration::user::IService" 2220 "Cmd2xxx_2220"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::migration::user::IService" 2230 "Cmd2xxx_2230"
  rc-ok)

(defipc-command "nn::migration::user::IService" 2231 "Cmd2xxx_2231"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::migration::user::IService" 2232 "Cmd2xxx_2232"
  :outs ((out-raw (bytes #x21 1)))
  (sysh-zero-out out-raw 33) rc-ok)

(defipc-command "nn::migration::user::IService" 2233 "Cmd2xxx_2233"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::migration::user::IService" 2234 "Cmd2xxx_2234"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::migration::user::IService" 2250 "Cmd2xxx_2250"
  :args ((in-raw (bytes #x18 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::migration::user::IService" 2260 "Cmd2xxx_2260"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::migration::user::IService" 2270 "Cmd2xxx_2270"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::migration::user::IService" 2280 "Cmd2xxx_2280"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::migration::detail::IAsyncContext"))
  (sysmisc-give out-obj0 "nn::migration::detail::IAsyncContext"))

(defipc-command "nn::migration::user::IService" 2310 "Cmd2xxx_2310"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::migration::user::IService" 2400 "Cmd2xxx_2400"
  :args ((in-raw (bytes #x10 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::migration::user::IService" 2420 "Cmd2xxx_2420"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

;;; ---- ncm (71 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::ncm::IContentManager" 0 "CreateContentStorage"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 1 "CreateContentMetaDatabase"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 2 "VerifyContentStorage"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 3 "VerifyContentMetaDatabase"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 8 "CleanupContentMetaDatabase"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 9 "ActivateContentStorage"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 10 "InactivateContentStorage"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 11 "ActivateContentMetaDatabase"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 12 "InactivateContentMetaDatabase"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 13 "InvalidateRightsIdCache"
  rc-ok)

(defipc-command "nn::ncm::IContentManager" 14 "GetMemoryReport"
  :outs ((out-raw (bytes #x80 8)))
  (sysh-zero-out out-raw 128) rc-ok)

(defipc-command "nn::ncm::IContentManager" 15 "ActivateFsContentStorage"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 0 "Set"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 1 "Get"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 2 "Remove"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 3 "GetContentIdByType"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 4 "ListContentInfo"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 5 "List"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 6 "GetLatestContentMetaKey"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 7 "ListApplication"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 8 "Has"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 9 "HasAll"
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 10 "GetSize"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 11 "GetRequiredSystemVersion"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 12 "GetPatchId"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 13 "DisableForcibly"
  rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 14 "LookupOrphanContent"
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 15 "Commit"
  rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 16 "HasContent"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 17 "ListContentMetaInfo"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 18 "GetAttributes"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 19 "GetRequiredApplicationVersion"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 20 "GetContentIdByTypeAndIdOffset"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 21 "GetCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 22 "GetOwnerApplicationId"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 23 "GetContentAccessibilities"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 24 "GetContentInfoByType"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 25 "GetContentInfoByTypeAndIdOffset"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 26 "GetPlatform"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ncm::IContentMetaDatabase" 27 "Cmd27"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 0 "GeneratePlaceHolderId"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 1 "CreatePlaceHolder"
  :args ((in-raw (bytes #x28 8)))
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 2 "DeletePlaceHolder"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 3 "HasPlaceHolder"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 4 "WritePlaceHolder"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 5 "Register"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 6 "Delete"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 7 "Has"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 8 "GetPath"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 9 "GetPlaceHolderPath"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 10 "CleanupAllPlaceHolder"
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 11 "ListPlaceHolder"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 12 "GetContentCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 13 "ListContentId"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 14 "GetSizeFromContentId"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 15 "DisableForcibly"
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 16 "RevertToPlaceHolder"
  :args ((in-raw (bytes #x30 8)))
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 17 "SetPlaceHolderSize"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 18 "ReadContentIdFile"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 19 "GetRightsIdFromPlaceHolderId"
  :args ((in-raw (bytes #x11 1)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 20 "GetRightsIdFromContentId"
  :args ((in-raw (bytes #x11 1)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 21 "WriteContentForDebug"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 22 "GetFreeSpaceSize"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 #x400000000) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 23 "GetTotalSpaceSize"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 #x800000000) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 24 "FlushPlaceHolder"
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 25 "GetSizeFromPlaceHolderId"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 26 "RepairInvalidFileAttribute"
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 27 "GetRightsIdFromPlaceHolderIdWithCache"
  :args ((in-raw (bytes #x21 1)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::ncm::IContentStorage" 28 "RegisterPath"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 29 "ClearRegisteredPath"
  rc-ok)

(defipc-command "nn::ncm::IContentStorage" 30 "GetProgramId"
  :args ((in-raw (bytes #x11 1)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

;;; ---- ndrm (58 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 1 "Cmd1"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 2 "Cmd2"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 3 "Cmd3"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 4 "Cmd4"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 5 "Cmd5"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 6 "Cmd6"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 7 "Cmd7"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 8 "Cmd8"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 9 "Cmd9"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 10 "Cmd10"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 11 "Cmd11"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 12 "Cmd12"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 13 "Cmd13"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 14 "Cmd14"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 15 "Cmd15"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 16 "Cmd16"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 17 "Cmd17"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 18 "Cmd18"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 19 "Cmd19"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 20 "Cmd20"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 21 "Cmd21"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 22 "Cmd22"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 23 "Cmd23"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 24 "Cmd24"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 25 "Cmd25"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 26 "Cmd26"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 27 "Cmd27"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 28 "Cmd28"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 29 "Cmd29"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 30 "Cmd30"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 31 "Cmd31"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 32 "Cmd32"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 33 "Cmd33"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 34 "Cmd34"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 35 "Cmd35"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 36 "Cmd36"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 37 "Cmd37"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 38 "Cmd38"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 39 "Cmd39"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 40 "Cmd40"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 42 "Cmd42"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 43 "Cmd43"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 44 "Cmd44"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 45 "Cmd45"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 46 "Cmd46"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 47 "Cmd47"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 48 "Cmd48"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 49 "Cmd49"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 50 "Cmd50"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 51 "Cmd51"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 8000 "Cmd8000"
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 8001 "Cmd8001"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowAdminInterface" 8002 "Cmd8002"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowUserInterface" 1 "Cmd1"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowUserInterface" 2 "Cmd2"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowUserInterface" 3 "Cmd3"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ndrm::low::detail::INdrmLowUserInterface" 1000 "Cmd1000"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::ndrm::low::detail::INdrmLowUserInterface" 8000 "Cmd8000"
  rc-ok)

;;; ---- nfp (71 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::nfp::detail::IDebug" 0 "Initialize"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 1 "Finalize"
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 2 "ListDevices"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 3 "StartDetection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 4 "StopDetection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 5 "Mount"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 6 "Unmount"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 7 "OpenApplicationArea"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 8 "GetApplicationArea"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 9 "SetApplicationArea"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 10 "Flush"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 11 "Restore"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 12 "CreateApplicationArea"
  :args ((in-raw (bytes #xc 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 13 "GetTagInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 14 "GetRegisterInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 15 "GetCommonInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 16 "GetModelInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 17 "AttachActivateEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::nfp::detail::IDebug" 18 "AttachDeactivateEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::nfp::detail::IDebug" 19 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 20 "GetDeviceState"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 21 "GetNpadId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 22 "GetApplicationAreaSize"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 23 "AttachAvailabilityChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::nfp::detail::IDebug" 24 "RecreateApplicationArea"
  :args ((in-raw (bytes #xc 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 100 "Format"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 101 "GetAdminInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 102 "GetRegisterInfoPrivate"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 103 "SetRegisterInfoPrivate"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 104 "DeleteRegisterInfo"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 105 "DeleteApplicationArea"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 106 "ExistsApplicationArea"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 200 "GetAll"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 201 "SetAll"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 202 "FlushDebug"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 203 "BreakTag"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 204 "ReadBackupData"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 205 "WriteBackupData"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 206 "WriteNtf"
  :args ((in-raw (bytes #xc 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 300 "InitializeWithExtendedApplicationArea"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 301 "GetExtendedApplicationAreaInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 302 "GetExtendedApplicationArea"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfp::detail::IDebug" 303 "SetExtendedApplicationArea"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nfp::detail::IDebugManager" 0 "CreateInterface"
  :out-objects ((out-obj0 "nn::nfp::detail::IDebug"))
  (sysmisc-give out-obj0 "nn::nfp::detail::IDebug"))

(defipc-command "nn::nfp::detail::ISystem" 0 "Initialize"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 1 "Finalize"
  rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 2 "ListDevices"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 3 "StartDetection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 4 "StopDetection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 5 "Mount"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 6 "Unmount"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 10 "Flush"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 11 "Restore"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 13 "GetTagInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 14 "GetRegisterInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 15 "GetCommonInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 16 "GetModelInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 17 "AttachActivateEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::nfp::detail::ISystem" 18 "AttachDeactivateEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::nfp::detail::ISystem" 19 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 20 "GetDeviceState"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 21 "GetNpadId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 23 "AttachAvailabilityChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::nfp::detail::ISystem" 100 "Format"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 101 "GetAdminInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 102 "GetRegisterInfoPrivate"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 103 "SetRegisterInfoPrivate"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 104 "DeleteRegisterInfo"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 105 "DeleteApplicationArea"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfp::detail::ISystem" 106 "ExistsApplicationArea"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::nfp::detail::ISystemManager" 0 "CreateInterface"
  :out-objects ((out-obj0 "nn::nfp::detail::ISystem"))
  (sysmisc-give out-obj0 "nn::nfp::detail::ISystem"))

;;; ---- ngc (2 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::ngc::t::detail::IService" 0 "Match"
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ngc::t::detail::IService" 1 "Filter"
  :buffers ((buf0 #xa) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

;;; ---- nim (270 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::nim::detail::IAsyncData" 0 "Get"
  rc-ok)

(defipc-command "nn::nim::detail::IAsyncData" 1 "Cancel"
  rc-ok)

(defipc-command "nn::nim::detail::IAsyncData" 2 "GetSize"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::nim::detail::IAsyncData" 3 "Read"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::nim::detail::IAsyncData" 4 "GetETag"
  :outs ((out-raw (bytes #x48 8)))
  (sysh-zero-out out-raw 72) rc-ok)

(defipc-command "nn::nim::detail::IAsyncData" 5 "GetErrorContext"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nim::detail::IAsyncProgressResult" 0 "Get"
  rc-ok)

(defipc-command "nn::nim::detail::IAsyncProgressResult" 1 "Cancel"
  rc-ok)

(defipc-command "nn::nim::detail::IAsyncProgressResult" 2 "GetProgress"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::nim::detail::IAsyncProgressResult" 3 "GetErrorContext"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nim::detail::IAsyncResult" 0 "Get"
  rc-ok)

(defipc-command "nn::nim::detail::IAsyncResult" 1 "Cancel"
  rc-ok)

(defipc-command "nn::nim::detail::IAsyncResult" 2 "GetErrorContext"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nim::detail::IAsyncValue" 0 "GetSize"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::nim::detail::IAsyncValue" 1 "Get"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nim::detail::IAsyncValue" 2 "Cancel"
  rc-ok)

(defipc-command "nn::nim::detail::IAsyncValue" 3 "GetErrorContext"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 0 "CreateSystemUpdateTask"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 1 "DestroySystemUpdateTask"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 2 "ListSystemUpdateTask"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 3 "RequestSystemUpdateTaskRun"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 4 "GetSystemUpdateTaskInfo"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x40 8)))
  (sysh-zero-out out-raw 64) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 5 "CommitSystemUpdateTask"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 6 "CreateNetworkInstallTaskDeprecated"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 7 "DestroyNetworkInstallTask"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 8 "ListNetworkInstallTask"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 9 "RequestNetworkInstallTaskRun"
  :args ((in-raw (bytes #x11 1)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 10 "GetNetworkInstallTaskInfo"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x60 8)))
  (sysh-zero-out out-raw 96) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 11 "CommitNetworkInstallTask"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 12 "RequestLatestSystemUpdateMeta"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncValue"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncValue")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 14 "ListApplicationNetworkInstallTask"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 15 "ListNetworkInstallTaskContentMeta"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 16 "RequestLatestVersion"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncValue"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncValue")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 17 "SetNetworkInstallTaskAttribute"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 18 "AddNetworkInstallTaskContentMeta"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 19 "GetDownloadedSystemDataPath"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 20 "CalculateNetworkInstallTaskRequiredSize"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 21 "IsExFatDriverIncluded"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 22 "GetBackgroundDownloadStressTaskInfo"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 23 "RequestDeviceAuthenticationToken"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncValue"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncValue")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 24 "RequestGameCardRegistrationStatus"
  :buffers ((buf0 #x5) (buf1 #x5) (buf2 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncValue"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncValue")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 25 "RequestRegisterGameCard"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x5) (buf2 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 26 "RequestRegisterNotificationToken"
  :args ((in-raw (bytes #x28 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 27 "RequestDownloadTaskList"
  :args ((in-raw (bytes #x48 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 28 "RequestApplicationControl"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncValue"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncValue")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 29 "RequestLatestApplicationControl"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncValue"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncValue")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 30 "RequestVersionList"
  :args ((in-raw (bytes #x48 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 31 "CreateApplyDeltaTask"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 32 "DestroyApplyDeltaTask"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 33 "ListApplicationApplyDeltaTask"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 34 "RequestApplyDeltaTaskRun"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 35 "GetApplyDeltaTaskInfo"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 36 "ListApplyDeltaTaskContentMeta"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 37 "CommitApplyDeltaTask"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 38 "CalculateApplyDeltaTaskRequiredSize"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 39 "PrepareShutdown"
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 40 "ListApplyDeltaTask"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 41 "ClearNotEnoughSpaceStateOfApplyDeltaTask"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 42 "CreateApplyDeltaTaskFromDownloadTask"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 43 "GetBackgroundApplyDeltaStressTaskInfo"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 44 "GetApplyDeltaTaskRequiredStorage"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 45 "CalculateNetworkInstallTaskContentsSize"
  :args ((in-raw (bytes #x28 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 46 "PrepareShutdownForSystemUpdate"
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 48 "CommitNetworkInstallTaskPartially"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 49 "ListNetworkInstallTaskCommittedContentMeta"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 50 "ListNetworkInstallTaskNotCommittedContentMeta"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 51 "FindMaxRequiredSystemVersionOfTask"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 52 "GetNetworkInstallTaskErrorContext"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 53 "CreateLocalCommunicationReceiveApplicationTask"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 54 "DestroyLocalCommunicationReceiveApplicationTask"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 55 "ListLocalCommunicationReceiveApplicationTask"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 56 "RequestLocalCommunicationReceiveApplicationTaskRun"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 57 "GetLocalCommunicationReceiveApplicationTaskInfo"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x38 8)))
  (sysh-zero-out out-raw 56) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 58 "CommitLocalCommunicationReceiveApplicationTask"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 59 "ListLocalCommunicationReceiveApplicationTaskContentMeta"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 60 "CreateLocalCommunicationSendApplicationTask"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 61 "RequestLocalCommunicationSendApplicationTaskRun"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 62 "GetLocalCommunicationReceiveApplicationTaskErrorContext"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 63 "GetLocalCommunicationSendApplicationTaskInfo"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 64 "DestroyLocalCommunicationSendApplicationTask"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 65 "GetLocalCommunicationSendApplicationTaskErrorContext"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 66 "CalculateLocalCommunicationReceiveApplicationTaskRequiredSize"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 67 "ListApplicationLocalCommunicationReceiveApplicationTask"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 68 "ListApplicationLocalCommunicationSendApplicationTask"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 69 "CreateLocalCommunicationReceiveSystemUpdateTask"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 70 "DestroyLocalCommunicationReceiveSystemUpdateTask"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 71 "ListLocalCommunicationReceiveSystemUpdateTask"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 72 "RequestLocalCommunicationReceiveSystemUpdateTaskRun"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 73 "GetLocalCommunicationReceiveSystemUpdateTaskInfo"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x38 8)))
  (sysh-zero-out out-raw 56) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 74 "CommitLocalCommunicationReceiveSystemUpdateTask"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 75 "GetLocalCommunicationReceiveSystemUpdateTaskErrorContext"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 76 "CreateLocalCommunicationSendSystemUpdateTask"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 77 "RequestLocalCommunicationSendSystemUpdateTaskRun"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 78 "GetLocalCommunicationSendSystemUpdateTaskInfo"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 79 "DestroyLocalCommunicationSendSystemUpdateTask"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 80 "GetLocalCommunicationSendSystemUpdateTaskErrorContext"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 81 "ListLocalCommunicationSendSystemUpdateTask"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 82 "GetReceivedSystemDataPath"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 83 "CalculateApplyDeltaTaskOccupiedSize"
  :args ((in-raw (bytes #x11 1)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 84 "ReloadErrorSimulation"
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 85 "ListNetworkInstallTaskContentMetaFromInstallMeta"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 86 "ListNetworkInstallTaskOccupiedSize"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 87 "RequestQueryAvailableELicenses"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 88 "RequestAssignELicenses"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 89 "RequestExtendELicenses"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 90 "RequestSyncELicenses"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 92 "RequestQueryRevokeReason"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 93 "RequestReportActiveELicenses"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 94 "RequestReportActiveELicensesPassively"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 95 "RequestRegisterDynamicRightsNotificationToken"
  :args ((in-raw (bytes #x28 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 96 "RequestAssignAllDeviceLinkedELicenses"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 97 "RequestRevokeAllELicenses"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 98 "RequestPrefetchForDynamicRights"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 99 "CreateNetworkInstallTask"
  :args ((in-raw (bytes #x50 8)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 100 "ListNetworkInstallTaskRightsIds"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 101 "RequestDownloadETickets"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 102 "RequestQueryDownloadableContents"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 103 "DeleteNetworkInstallTaskContentMeta"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 104 "RequestIssueEdgeTokenForDebug"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 105 "RequestQueryAvailableELicenses2"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 106 "RequestAssignELicenses2"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 107 "GetNetworkInstallTaskStateCounter"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 108 "InvalidateDynamicRightsNaIdTokenCacheForDebug"
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 109 "ListNetworkInstallTaskPartialInstallContentMeta"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 110 "ListNetworkInstallTaskRightsIdsFromIndex"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 111 "AddNetworkInstallTaskContentMetaForUser"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 112 "RequestAssignELicensesAndDownloadETickets"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 113 "RequestQueryAvailableCommonELicenses"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 114 "SetNetworkInstallTaskExtendedAttribute"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 115 "GetNetworkInstallTaskExtendedAttribute"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 116 "GetAllocatorInfo"
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 117 "RequestQueryDownloadableContentsByApplicationId"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 118 "MarkNoDownloadRightsErrorResolved"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 119 "GetApplyDeltaTaskAllAppliedContentMeta"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 120 "PrioritizeNetworkInstallTask"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 121 "RequestQueryAvailableCommonELicenses2"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 122 "RequestAssignCommonELicenses"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 123 "RequestAssignCommonELicenses2"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 124 "IsNetworkInstallTaskFrontOfQueue"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 125 "PrioritizeApplyDeltaTask"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 126 "RerouteDownloadingPatch"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 127 "UnmarkNoDownloadRightsErrorResolved"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 128 "RequestContentsSize"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncValue"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncValue")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 129 "RequestContentsAuthorizationToken"
  :args ((in-raw (bytes #x50 8)))
  :buffers ((buf0 #x5) (buf1 #x5) (buf2 #x5) (buf3 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 130 "RequestCdnVendorDiscovery"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 131 "RefreshDebugAvailability"
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 132 "ClearResponseSimulationEntry"
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 133 "RegisterResponseSimulationEntry"
  :args ((in-raw (bytes #xc 4)))
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 134 "GetProcessedCdnVendors"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 135 "RefreshRuntimeBehaviorsForDebug"
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 136 "RequestOnlineSubscriptionFreeTrialAvailability"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncValue"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncValue")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 137 "GetNetworkInstallTaskContentMetaCount"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 138 "RequestRevokeELicenses"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 139 "EnableNetworkConnectionToUseApplicationCore"
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 140 "DisableNetworkConnectionToUseApplicationCore"
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 141 "IsNetworkConnectionEnabledToUseApplicationCore"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 142 "RequestCheckSafeSystemVersion"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 143 "RequestApplicationIcon"
  :args ((in-raw (bytes #x20 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 144 "RequestDownloadIdbeIconFile"
  :args ((in-raw (bytes #x18 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 147 "Cmd147"
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 148 "Cmd148"
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 150 "Cmd150"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 151 "Cmd151"
  :args ((in-raw (bytes #x18 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 152 "Cmd152"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 153 "Cmd153"
  :args ((in-raw (bytes #x18 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 154 "Cmd154"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 155 "Cmd155"
  :args ((in-raw (bytes #x22 2)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 156 "Cmd156"
  :args ((in-raw (bytes #x22 2)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 157 "Cmd157"
  :args ((in-raw (bytes #x6a 2)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 158 "Cmd158"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 159 "Cmd159"
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 160 "Cmd160"
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 161 "Cmd161"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 162 "Cmd162"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 163 "Cmd163"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncValue"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncValue")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 164 "Cmd164"
  :args ((in-raw (bytes #x18 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 165 "Cmd165"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 166 "Cmd166"
  :args ((in-raw (bytes #x50 8)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 167 "Cmd167"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 168 "Cmd168"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 169 "Cmd169"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 170 "Cmd170"
  :buffers ((buf0 #x5) (buf1 #x5))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 171 "Cmd171"
  :args ((in-raw (bytes #x11 1)))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 172 "Cmd172"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncValue"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncValue")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 173 "Cmd173"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 174 "Cmd174"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncValue"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncValue")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 175 "Cmd175"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 176 "Cmd176"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 177 "Cmd177"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::nim::detail::INetworkInstallManager" 2000 "Cmd2000"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2001 "Cmd2001"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2002 "Cmd2002"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2003 "Cmd2003"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2004 "Cmd2004"
  :args ((in-raw (bytes #x28 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2007 "Cmd2007"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2011 "Cmd2011"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2012 "Cmd2012"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2013 "Cmd2013"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2014 "Cmd2014"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2015 "Cmd2015"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2016 "Cmd2016"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2017 "Cmd2017"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2018 "Cmd2018"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2019 "Cmd2019"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2020 "Cmd2020"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2021 "Cmd2021"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2022 "Cmd2022"
  :args ((in-raw (bytes #x20 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2023 "Cmd2023"
  :args ((in-raw (bytes #x25 1)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2024 "Cmd2024"
  :args ((in-raw (bytes #x25 1)))
  :buffers ((buf0 #x15) (buf1 #x15))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2025 "Cmd2025"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2026 "Cmd2026"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2027 "Cmd2027"
  :args ((in-raw (bytes #x40 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2028 "Cmd2028"
  :args ((in-raw (bytes #x40 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2029 "Cmd2029"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2030 "Cmd2030"
  :args ((in-raw (bytes #x22 2)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2031 "Cmd2031"
  :args ((in-raw (bytes #x25 1)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2032 "Cmd2032"
  :args ((in-raw (bytes #x25 1)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2033 "Cmd2033"
  :args ((in-raw (bytes #x18 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2034 "Cmd2034"
  :args ((in-raw (bytes #x25 1)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2035 "Cmd2035"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2036 "Cmd2036"
  :args ((in-raw (bytes #x20 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2037 "Cmd2037"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2038 "Cmd2038"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2039 "Cmd2039"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2040 "Cmd2040"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2041 "Cmd2041"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2042 "Cmd2042"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2043 "Cmd2043"
  :args ((in-raw (bytes #x20 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2044 "Cmd2044"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2045 "Cmd2045"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2046 "Cmd2046"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2047 "Cmd2047"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2048 "Cmd2048"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2049 "Cmd2049"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2050 "Cmd2050"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 2051 "Cmd2051"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 3000 "RequestLatestApplicationIcon"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::INetworkInstallManager" 3001 "RequestDownloadIdbeLatestIconFile"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncData"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncData")))

(defipc-command "nn::nim::detail::IShopServiceAccessServerInterface" 1 "RefreshDebugAvailability"
  rc-ok)

(defipc-command "nn::nim::detail::IShopServiceAccessServerInterface" 2 "ClearDebugResponse"
  rc-ok)

(defipc-command "nn::nim::detail::IShopServiceAccessServerInterface" 3 "RegisterDebugResponse"
  :args ((in-raw (bytes #xc 4)))
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::nim::detail::IShopServiceAccessSystemInterface" 0 "RegisterSpecialClient"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::nim::detail::IShopServiceAccessSystemInterface" 1 "UnregisterSpecialClient"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::nim::detail::IShopServiceAsync" 0 "Cancel"
  rc-ok)

(defipc-command "nn::nim::detail::IShopServiceAsync" 1 "GetSize"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::nim::detail::IShopServiceAsync" 2 "Read"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::nim::detail::IShopServiceAsync" 3 "GetErrorCode"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::nim::detail::IShopServiceAsync" 4 "Request"
  rc-ok)

(defipc-command "nn::nim::detail::IShopServiceAsync" 5 "Prepare"
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::nim::detail::IShopServiceManager" 0 "RequestDeviceAuthenticationToken"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncValue"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncValue")))

(defipc-command "nn::nim::detail::IShopServiceManager" 1 "RequestCachedDeviceAuthenticationToken"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncValue"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncValue")))

(defipc-command "nn::nim::detail::IShopServiceManager" 2 "RequestEdgeToken"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncValue"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncValue")))

(defipc-command "nn::nim::detail::IShopServiceManager" 3 "RequestCachedEdgeToken"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncValue"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncValue")))

(defipc-command "nn::nim::detail::IShopServiceManager" 100 "RequestRegisterDeviceAccount"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::IShopServiceManager" 101 "RequestUnregisterDeviceAccount"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::IShopServiceManager" 107 "IsOwnDeviceId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::nim::detail::IShopServiceManager" 108 "RevertSystemSaveDataOfDeviceAccountForDebug"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nim::detail::IShopServiceManager" 200 "RequestRegisterNotificationToken"
  :args ((in-raw (bytes #x28 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::IShopServiceManager" 300 "RequestUnlinkDevice"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::IShopServiceManager" 301 "RequestUnlinkDeviceIntegrated"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::IShopServiceManager" 302 "RequestLinkDevice"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::IShopServiceManager" 304 "RequestUnlinkDeviceAll"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncResult"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncResult")))

(defipc-command "nn::nim::detail::IShopServiceManager" 306 "RequestDeviceLinkStatus"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncValue"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncValue")))

(defipc-command "nn::nim::detail::IShopServiceManager" 500 "RequestSyncTicketLegacy"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncProgressResult"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncProgressResult")))

(defipc-command "nn::nim::detail::IShopServiceManager" 502 "RequestDownloadTicketForPrepurchasedContents"
  :args ((in-raw (bytes #x14 4)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncValue"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncValue")))

(defipc-command "nn::nim::detail::IShopServiceManager" 503 "RequestSyncTicket"
  :args ((in-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncProgressResult"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncProgressResult")))

(defipc-command "nn::nim::detail::IShopServiceManager" 504 "RequestDownloadTicketForPrepurchasedContents2"
  :args ((in-raw (bytes #x10 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncValue"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncValue")))

(defipc-command "nn::nim::detail::IShopServiceManager" 505 "RequestDownloadTicketForPrepurchasedContentsForAccount"
  :args ((in-raw (bytes #x28 8)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::nim::detail::IAsyncValue"))
  (si-seq (sysmisc-event out-handle0 1) (sysmisc-give out-obj0 "nn::nim::detail::IAsyncValue")))

(defipc-command "nn::nim::detail::IShopServiceManager" 600 "IsInitialLaunchFinished"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::nim::detail::IShopServiceManager" 601 "NotifyFinishInitialLaunch"
  rc-ok)

;;; ---- npns (81 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::npns::IFuture" 1 "Cmd1"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::npns::IFuture" 2 "Cmd2"
  rc-ok)

(defipc-command "nn::npns::IFuture" 3 "Cmd3"
  rc-ok)

(defipc-command "nn::npns::IFuture" 10 "Cmd10"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::npns::INotificationReceiver" 5 "ListenToByName"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 2 "ListenTo"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 3 "Receive"
  :args ((in-raw (bytes #x2 2)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 4 "ReceiveRaw"
  :args ((in-raw (bytes #x2 2)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 6 "ListenUndelivered"
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 8 "ListenToByName"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 11 "SubscribeTopic"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 12 "UnsubscribeTopic"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 14 "SubscribeTopicByAccount"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 15 "UnsubscribeTopicByAccount"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 16 "DownloadSubscriptionList"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 17 "Cmd17"
  :out-objects ((out-obj0 "nn::npns::ISubscriptionUpdateNotifier"))
  (sysmisc-give out-obj0 "nn::npns::ISubscriptionUpdateNotifier"))

(defipc-command "nn::npns::INpnsSystem" 21 "CreateToken"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x28 8)))
  (sysh-zero-out out-raw 40) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 22 "CreateTokenWithApplicationId"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x28 8)))
  (sysh-zero-out out-raw 40) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 23 "DestroyToken"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 24 "DestroyTokenWithApplicationId"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 25 "QueryIsTokenValid"
  :args ((in-raw (bytes #x28 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 26 "ListenToMyApplicationId"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 27 "DestroyTokenAll"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 28 "CreateTokenWithName"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x28 8)))
  (sysh-zero-out out-raw 40) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 29 "DestroyTokenWithName"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 31 "UploadTokenToBaaS"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 32 "DestroyTokenForBaaS"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 33 "CreateTokenForBaas"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x28 8)))
  (sysh-zero-out out-raw 40) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 35 "LinkNsaId"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 36 "UnlinkNsaId"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 37 "RelinkNsaId"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 40 "GetNetworkServiceAccountIdTokenRequestEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::npns::INpnsSystem" 41 "TryPopNetworkServiceAccountIdTokenRequestUid"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 42 "SetNetworkServiceAccountIdTokenSuccess"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::npns::INpnsSystem" 43 "SetNetworkServiceAccountIdTokenFailure"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 44 "SetUidList"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 45 "PutDigitalTwinKeyValue"
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 51 "DeleteDigitalTwinKeyValue"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 52 "Cmd52"
  :buffers ((buf0 #x6) (buf1 #x9))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 53 "Cmd53"
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::npns::INpnsSystem" 60 "Cmd60"
  :buffers ((buf0 #x15))
  :out-objects ((out-obj0 "nn::npns::IFuture"))
  (sysmisc-give out-obj0 "nn::npns::IFuture"))

(defipc-command "nn::npns::INpnsSystem" 61 "Cmd61"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 70 "Cmd70"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9) (buf1 #x5))
  :out-objects ((out-obj0 "nn::npns::IFuture"))
  (sysmisc-give out-obj0 "nn::npns::IFuture"))

(defipc-command "nn::npns::INpnsSystem" 101 "Suspend"
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 102 "Resume"
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 104 "GetStatistics"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 105 "GetPlayReportRequestEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::npns::INpnsSystem" 106 "GetLastNotifiedTime"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *si-kv-16*) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 107 "SetLastNotifiedTime"
  :args ((in-raw (bytes #x8 8)))
  (setq *si-kv-16* (wr64 in-raw)) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 111 "GetJid"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 112 "CreateJid"
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 113 "DestroyJid"
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 114 "AttachJid"
  :buffers ((buf0 #x9) (buf1 #x9))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 115 "DetachJid"
  :buffers ((buf0 #xa) (buf1 #xa))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 141 "Cmd141"
  :buffers ((buf0 #x9))
  :out-objects ((out-obj0 "nn::npns::IFuture"))
  (sysmisc-give out-obj0 "nn::npns::IFuture"))

(defipc-command "nn::npns::INpnsSystem" 142 "Cmd142"
  :buffers ((buf0 #x9))
  :out-objects ((out-obj0 "nn::npns::IFuture"))
  (sysmisc-give out-obj0 "nn::npns::IFuture"))

(defipc-command "nn::npns::INpnsSystem" 143 "Cmd143"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9))
  :out-objects ((out-obj0 "nn::npns::IFuture"))
  (sysmisc-give out-obj0 "nn::npns::IFuture"))

(defipc-command "nn::npns::INpnsSystem" 144 "Cmd144"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x9))
  :out-objects ((out-obj0 "nn::npns::IFuture"))
  (sysmisc-give out-obj0 "nn::npns::IFuture"))

(defipc-command "nn::npns::INpnsSystem" 145 "Cmd145"
  :args ((in-raw (bytes #x10 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::npns::IFuture"))
  (sysmisc-give out-obj0 "nn::npns::IFuture"))

(defipc-command "nn::npns::INpnsSystem" 146 "Cmd146"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x9))
  :out-objects ((out-obj0 "nn::npns::IFuture"))
  (sysmisc-give out-obj0 "nn::npns::IFuture"))

(defipc-command "nn::npns::INpnsSystem" 147 "Cmd147"
  :buffers ((buf0 #x9) (buf1 #x9))
  :out-objects ((out-obj0 "nn::npns::IFuture"))
  (sysmisc-give out-obj0 "nn::npns::IFuture"))

(defipc-command "nn::npns::INpnsSystem" 151 "GetStateWithHandover"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::npns::INpnsSystem" 152 "GetStateChangeEventWithHandover"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::npns::INpnsSystem" 153 "GetDropEventWithHandover"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::npns::INpnsSystem" 154 "CreateTokenAsync"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::npns::ICreateTokenAsyncContext"))
  (sysmisc-give out-obj0 "nn::npns::ICreateTokenAsyncContext"))

(defipc-command "nn::npns::INpnsSystem" 155 "CreateTokenAsyncWithApplicationId"
  :args ((in-raw (bytes #x18 8)))
  :out-objects ((out-obj0 "nn::npns::ICreateTokenAsyncContext"))
  (sysmisc-give out-obj0 "nn::npns::ICreateTokenAsyncContext"))

(defipc-command "nn::npns::INpnsSystem" 156 "CreateTokenWithNameAsync"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x9))
  :out-objects ((out-obj0 "nn::npns::ICreateTokenAsyncContext"))
  (sysmisc-give out-obj0 "nn::npns::ICreateTokenAsyncContext"))

(defipc-command "nn::npns::INpnsSystem" 161 "GetRequestChangeStateCancelEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::npns::INpnsSystem" 162 "RequestChangeStateForceTimedWithCancelEvent"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 201 "RequestChangeStateForceTimed"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 202 "RequestChangeStateForceAsync"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 203 "Cmd203"
  rc-ok)

(defipc-command "nn::npns::INpnsSystem" 204 "Cmd204"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::npns::INpnsUser" 8 "ListenToByName"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::npns::INpnsUser" 104 "GetStatistics"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::npns::INpnsUser" 111 "GetJid"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::npns::INpnsUser" 151 "GetStateWithHandover"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::npns::INpnsUser" 152 "GetStateChangeEventWithHandover"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::npns::INpnsUser" 153 "GetDropEventWithHandover"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::npns::ISubscriptionUpdateNotifier" 1 "Cmd1"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::npns::ISubscriptionUpdateNotifier" 2 "Cmd2"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

;;; ---- nv (11 commands) [UNVERIFIED] --------------------------------

(defipc-command "nv::gemcontrol::INvGemControl" 0 "Initialize_2"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nv::gemcontrol::INvGemControl" 1 "GetEventHandle"
  :outs ((out-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  (sysh-zero-out out-raw 4) (sysmisc-event out-handle0 0))

(defipc-command "nv::gemcontrol::INvGemControl" 2 "ControlNotification"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nv::gemcontrol::INvGemControl" 3 "SetNotificationPerm"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nv::gemcontrol::INvGemControl" 4 "SetCoreDumpPerm"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nv::gemcontrol::INvGemControl" 6 "Reset"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nv::gemcontrol::INvGemControl" 7 "GetAruid2"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nv::gemcoredump::INvGemCoreDump" 0 "Initialize_3"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nv::gemcoredump::INvGemCoreDump" 1 "GetAruid_2"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nv::gemcoredump::INvGemCoreDump" 3 "GetNextBlockSize"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nv::gemcoredump::INvGemCoreDump" 4 "ReadNextBlock2"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 16) rc-ok)

;;; ---- nvdrv (5 commands) [UNVERIFIED] --------------------------------

(defipc-command "nns::nvdrv::INvDrvDebugFSServices" 0 "DebugFSOpen"
  :handles ((handle0 copy))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nns::nvdrv::INvDrvDebugFSServices" 1 "DebugFSClose"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nns::nvdrv::INvDrvDebugFSServices" 2 "GetDebugFSKeys"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nns::nvdrv::INvDrvDebugFSServices" 3 "GetDebugFSValue"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5) (buf1 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nns::nvdrv::INvDrvDebugFSServices" 4 "SetDebugFSValue"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

;;; ---- olsc (148 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::olsc::srv::IAsyncDataTransferPolicyRequest" 0 "GetResult"
  rc-ok)

(defipc-command "nn::olsc::srv::IAsyncDataTransferPolicyRequest" 1 "Cancel"
  rc-ok)

(defipc-command "nn::olsc::srv::IAsyncDataTransferPolicyRequest" 2 "IsAvailable"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::olsc::srv::IAsyncDataTransferPolicyRequest" 3 "GetSystemEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::olsc::srv::IAsyncDataTransferPolicyRequest" 100 "GetDataTransferPolicy"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::olsc::srv::IAsyncListData" 0 "GetResult"
  rc-ok)

(defipc-command "nn::olsc::srv::IAsyncListData" 1 "Cancel"
  rc-ok)

(defipc-command "nn::olsc::srv::IAsyncListData" 2 "IsAvailable"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::olsc::srv::IAsyncListData" 3 "GetSystemEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::olsc::srv::IAsyncListData" 100 "GetDataCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::IAsyncListData" 101 "GetData"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::IAsyncTransferRequest" 0 "GetResult"
  rc-ok)

(defipc-command "nn::olsc::srv::IAsyncTransferRequest" 1 "Cancel"
  rc-ok)

(defipc-command "nn::olsc::srv::IAsyncTransferRequest" 2 "IsAvailable"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::olsc::srv::IAsyncTransferRequest" 3 "GetSystemEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::olsc::srv::IAsyncTransferRequest" 100 "GetOperationProgressInfo"
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::olsc::srv::IDaemonController" 0 "GetApplicationAutoTransferSetting"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::olsc::srv::IDaemonController" 1 "SetApplicationAutoTransferSetting"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IDaemonController" 2 "GetGlobalAutoUploadSetting"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::olsc::srv::IDaemonController" 3 "SetGlobalAutoUploadSetting"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IDaemonController" 4 "RunTransferTaskAutonomyRegistration"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IDaemonController" 5 "GetGlobalAutoDownloadSetting"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::olsc::srv::IDaemonController" 6 "SetGlobalAutoDownloadSetting"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IDaemonController" 10 "CreateForbiddenSaveDataInidication"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::olsc::srv::IForbiddenSaveDataIndication"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IForbiddenSaveDataIndication"))

(defipc-command "nn::olsc::srv::IDaemonController" 11 "StopAutonomyTaskExecution"
  :out-objects ((out-obj0 "nn::olsc::srv::IRemoteStorageController"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IRemoteStorageController"))

(defipc-command "nn::olsc::srv::IDaemonController" 12 "GetAutonomyTaskStatus"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::olsc::srv::IDaemonController" 13 "Cmd13"
  :out-objects ((out-obj0 "xspe::stub::IObject") (out-obj1 "xspe::stub::IObject"))
  (si-seq (sysmisc-give out-obj0 "xspe::stub::IObject") (sysmisc-give out-obj1 "xspe::stub::IObject")))

(defipc-command "nn::olsc::srv::IForbiddenSaveDataIndication" 0 "Update"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::olsc::srv::INativeHandleHolder" 0 "GetNativeHandle"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 15 "SetCustomData"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 16 "DeleteSaveDataBackupSetting"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 18 "GetSaveDataBackupInfoCache"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 19 "UpdateSaveDataBackupInfoCacheAsync"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 22 "DeleteSaveDataBackupAsync"
  :args ((in-raw (bytes #x18 8)))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 25 "ListDownloadableSaveDataBackupInfoAsync"
  :args ((in-raw (bytes #x18 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncListData"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncListData"))

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 26 "DownloadSaveDataBackupAsync"
  :args ((in-raw (bytes #x18 8)))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncTransferRequest"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncTransferRequest"))

(defipc-command "nn::olsc::srv::IOlscServiceForApplication" 27 "UploadSaveDataBackupAsync"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncTransferRequest"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncTransferRequest"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 0 "GetTransferTaskListController"
  :out-objects ((out-obj0 "nn::olsc::srv::ITransferTaskListController"))
  (sysmisc-give out-obj0 "nn::olsc::srv::ITransferTaskListController"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1 "GetRemoteStorageController"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::olsc::srv::IRemoteStorageController"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IRemoteStorageController"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 2 "GetDaemonController"
  :out-objects ((out-obj0 "nn::olsc::srv::IDaemonController"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IDaemonController"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 10 "PrepareDeleteUserProperty"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 11 "DeleteUserSaveDataProperty"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 12 "InvalidateMountCache"
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 13 "DeleteDeviceSaveDataProperty"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 100 "ListTransferTaskErrorInfo"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 101 "GetTransferTaskErrorInfoCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 102 "RemoveTransferTaskErrorInfo0"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 103 "GetTransferTaskErrorInfo0"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 104 "GetTransferTaskErrorInfoUpdateNativeHandleHolder"
  :out-objects ((out-obj0 "nn::olsc::srv::INativeHandleHolder"))
  (sysmisc-give out-obj0 "nn::olsc::srv::INativeHandleHolder"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 105 "GetTransferTaskErrorInfo"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 200 "GetDataTransferPolicy"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 201 "DeleteDataTransferPolicyCache"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 203 "RequestUpdateDataTransferPolicyCacheAsync"
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 204 "ClearDataTransferPolicyCache"
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 205 "RequestGetDataTransferPolicyAsync"
  :args ((in-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncDataTransferPolicyRequest"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncDataTransferPolicyRequest"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 206 "Cmd206"
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 300 "GetUserSaveDataProperty"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 301 "SetUserSaveDataProperty"
  :args ((in-raw (bytes #x30 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 302 "Cmd302"
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 400 "CleanupSaveDataBackupContextForSpecificApplications"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 900 "DeleteAllTransferTask"
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 902 "DeleteAllSeriesInfo"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 903 "DeleteAllSdaInfoCache"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 904 "DeleteAllApplicationSetting"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 905 "DeleteAllTransferTaskErrorInfo"
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 906 "RegisterTransferTaskErrorInfo"
  :args ((in-raw (bytes #x30 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 907 "AddSaveDataArchiveInfoCache"
  :args ((in-raw (bytes #x78 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 908 "DeleteSeriesInfo"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 909 "GetSeriesInfo"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 910 "RemoveTransferTaskErrorInfo"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 911 "DeleteAllSeriesInfoForSaveDataBackup"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 912 "DeleteSeriesInfoForSaveDataBackup"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 913 "GetSeriesInfoForSaveDataBackup"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 914 "Cmd914"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1000 "Cmd1000"
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1100 "RepairUpdateIssueInfoCacheAync"
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1110 "RepairGetIssueInfo"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1111 "RepairListIssueInfo"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1112 "RepairListOperationPermissionInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1113 "RepairListDataInfoForRepairedSaveDataDownload"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1114 "RepairListDataInfoForOriginalSaveDataDownload"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1120 "RepairUploadSaveDataAsync"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1121 "RepairUploadSaveDataAsync1"
  :args ((in-raw (bytes #x18 8)))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1122 "RepairDownloadRepairedSaveDataAsync"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1123 "RepairDownloadOriginalSaveDataAsync"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 1124 "RepairGetOperationProgressInfo"
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::olsc::srv::IOlscServiceForSystemService" 10000 "GetOlscServiceForSystemService"
  :out-objects ((out-obj0 "nn::olsc::srv::IOlscServiceForSystemService"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IOlscServiceForSystemService"))

(defipc-command "nn::olsc::srv::IRemoteStorageController" 0 "RegisterUploadSaveDataTransferTask"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 1 "RegisterDownloadSaveDataTransferTask"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 3 "GetCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 6 "ClearDataInfoCache"
  rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 7 "RequestUpdateDataInfoCacheAsync"
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IRemoteStorageController" 8 "RequestUpdateDataInfoCacheOfSpecifiedApplicationAsync"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IRemoteStorageController" 9 "DeleteDataInfoCache"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 10 "GetDataNewness"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 11 "RequestDeleteDataAsync"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IRemoteStorageController" 12 "RegisterUploadSaveDataTransferTaskDetail"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 13 "RequestRegisterNotificationTokenAsync"
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IRemoteStorageController" 14 "GetDataNewnessByApplicationId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 15 "RegisterUploadSaveDataTransferTaskForAutonomyRegistration"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 16 "RequestCleanupToDeleteSaveDataArchiveAsync"
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IRemoteStorageController" 17 "ListDataInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 18 "GetDataInfo"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 19 "GetDataInfoCacheUpdateNativeHandleHolder"
  :out-objects ((out-obj0 "nn::olsc::srv::INativeHandleHolder"))
  (sysmisc-give out-obj0 "nn::olsc::srv::INativeHandleHolder"))

(defipc-command "nn::olsc::srv::IRemoteStorageController" 20 "RequestUpdateSaveDataBackupInfoCacheAsync"
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IRemoteStorageController" 21 "ListLoadedDataInfo"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 22 "GetLoadedDataInfo"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 23 "ApplyLoadedData"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 24 "DeleteLoadedData"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 25 "RegisterDownloadSaveDataTransferTaskForAutonomyRegistration"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 26 "Cmd26"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 27 "Cmd27"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x38 8)))
  (sysh-zero-out out-raw 56) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 28 "Cmd28"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 29 "Cmd29"
  :out-objects ((out-obj0 "nn::olsc::srv::IAsyncResult"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IAsyncResult"))

(defipc-command "nn::olsc::srv::IRemoteStorageController" 800 "Cmd800"
  :buffers ((buf0 #x5))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::olsc::srv::IRemoteStorageController" 900 "SetLoadedDataMissing"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::IRemoteStorageController" 901 "Cmd901"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 0 "GetTransferTaskCountForOcean"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 1 "GetTransferTaskInfoForOcean"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 2 "ListTransferTaskInfoForOcean"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 3 "DeleteTransferTaskForOcean"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 4 "RaiseTransferTaskPriorityForOcean"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 5 "GetTransferTaskEndEventNativeHandleHolder"
  :out-objects ((out-obj0 "nn::olsc::srv::INativeHandleHolder"))
  (sysmisc-give out-obj0 "nn::olsc::srv::INativeHandleHolder"))

(defipc-command "nn::olsc::srv::ITransferTaskListController" 6 "GetTransferTaskProgressForOcean"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 7 "GetTransferTaskLastResultForOcean"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 8 "StopNextTransferTaskExecution"
  :out-objects ((out-obj0 "nn::olsc::srv::IRemoteStorageController"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IRemoteStorageController"))

(defipc-command "nn::olsc::srv::ITransferTaskListController" 9 "GetTransferTaskStartEventNativeHandleHolder"
  :out-objects ((out-obj0 "nn::olsc::srv::INativeHandleHolder"))
  (sysmisc-give out-obj0 "nn::olsc::srv::INativeHandleHolder"))

(defipc-command "nn::olsc::srv::ITransferTaskListController" 10 "SuspendTransferTaskForOcean"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 11 "GetCurrentTransferTaskInfoForOcean"
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 12 "FindTransferTaskInfoForOcean"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 13 "CancelCurrentRepairTransferTask"
  rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 14 "GetRepairTransferTaskProgress"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 15 "EnsureExecutableForRepairTransferTask"
  rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 16 "GetTransferTaskCount"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 17 "GetTransferTaskInfo"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 18 "ListTransferTaskInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 19 "DeleteTransferTask"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 20 "RaiseTransferTaskPriority"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 21 "GetTransferTaskProgress"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 22 "GetTransferTaskLastResult"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 23 "SuspendTransferTask"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 24 "GetCurrentTransferTaskInfo"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 25 "FindTransferTaskInfo"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 26 "Cmd26"
  :out-objects ((out-obj0 "nn::olsc::srv::IRemoteStorageController"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IRemoteStorageController"))

(defipc-command "nn::olsc::srv::ITransferTaskListController" 27 "Cmd27"
  :out-objects ((out-obj0 "nn::olsc::srv::IRemoteStorageController"))
  (sysmisc-give out-obj0 "nn::olsc::srv::IRemoteStorageController"))

(defipc-command "nn::olsc::srv::ITransferTaskListController" 28 "Cmd28"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 29 "Cmd29"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::olsc::srv::ITransferTaskListController" 30 "Cmd30"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x38 8)))
  (sysh-zero-out out-raw 56) rc-ok)

;;; ---- omm (97 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::omm::detail::ICradleFirmwareUpdater" 0 "Start"
  rc-ok)

(defipc-command "nn::omm::detail::ICradleFirmwareUpdater" 1 "Finish"
  rc-ok)

(defipc-command "nn::omm::detail::ICradleFirmwareUpdater" 2 "GetUpdateDeviceStatus"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::omm::detail::ICradleFirmwareUpdater" 3 "GetUpdateProgress"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::omm::detail::ICradleFirmwareUpdater" 4 "GetUpdateDeviceStatusChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::omm::detail::ICradleFirmwareUpdater" 5 "GetUpdateProgress2"
  :outs ((out-raw (bytes #xc 4)))
  (sysh-zero-out out-raw 12) rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 2 "EnableAudioVisual"
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 3 "DisableAudioVisual"
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 4 "EnterSleepAndWait"
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 6 "FadeInDisplay"
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 7 "FadeOutDisplay"
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 8 "GetCradleFwVersion"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 9 "NotifyCecSettingsChanged"
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 10 "SetOperationModePolicy"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 12 "GetDefaultDisplayResolutionChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::omm::detail::IOperationModeManager" 13 "UpdateDefaultDisplayResolution"
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 14 "ShouldSleepOnBoot"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 15 "NotifyHdcpApplicationExecutionStarted"
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 16 "NotifyHdcpApplicationExecutionFinished"
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 17 "NotifyHdcpApplicationDrawingStarted"
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 18 "NotifyHdcpApplicationDrawingFinished"
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 19 "GetHdcpAuthenticationFailedEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::omm::detail::IOperationModeManager" 20 "GetHdcpAuthenticationFailedEmulationEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 21 "SetHdcpAuthenticationFailedEmulation"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 22 "GetHdcpStateChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::omm::detail::IOperationModeManager" 23 "GetHdcpState"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 24 "ShowCardUpdateProcessing"
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 25 "SetApplicationCecSettingsAndNotifyChanged"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 26 "GetOperationModeSystemInfo"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 27 "GetAppletFullAwakingSystemEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::omm::detail::IOperationModeManager" 28 "CreateCradleFirmwareUpdater"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::omm::detail::ICradleFirmwareUpdater"))
  (sysmisc-give out-obj0 "nn::omm::detail::ICradleFirmwareUpdater"))

(defipc-command "nn::omm::detail::IOperationModeManager" 29 "GetCradleStatusChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::omm::detail::IOperationModeManager" 40 "GetAudioMode"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-17*) rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 41 "SetAudioMode"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-17* (wr8 in-raw)) rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 50 "GetDisplayResolution"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 300 "Cmd300"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 301 "Cmd301"
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 500 "LblSwitchBacklightOnForAm"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 501 "LblSwitchBacklightOffForAm"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::omm::detail::IOperationModeManager" 900 "HideStartupLogo"
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 100 "CreateIndirectLayer"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 101 "DestroyIndirectLayer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 110 "CreateIndirectConsumerEndPoint"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 111 "DestroyIndirectConsumerEndPoint"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 200 "Deactivate"
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 210 "Activate"
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 300 "IsActivated"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 301 "CreateLayer"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 302 "DestroyLayer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 303 "GetLayerType"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 304 "GetLayerTargetKind"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 305 "GetLayerSourceKind"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 306 "SetLayerType_1"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 307 "SetLayerType_2"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 308 "SetLayerType_3"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 309 "SetLayerType_4"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 310 "SetLayerType_5"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 311 "SetLayerTarget_1"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 312 "SetLayerTarget_3_Value"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 313 "SetLayerTarget_2"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 314 "SetLayerSource_1"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 315 "SetLayerSource_2"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 316 "ImportSharedBuffer"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 330 "SetLayerForeground"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 340 "GetLayerManagedLayerId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 341 "GetLayerSubManagedLayerId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 342 "GetLayerIndirectProducerId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 343 "GetLayerSharedLayerId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 344 "SetLayerOrder"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 345 "SetLayerZ"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 346 "SetLayerTransparent"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 350 "SetLayerTransitionPending"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 351 "SetLayerConductor"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 360 "SetLayerOpaqueOnSecondary"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 361 "SetLayerTransparentOnSecondary"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 370 "SetLayerOpaqueOnPrimary"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 371 "SetLayerTransparentOnPrimary"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 400 "SetFillScreenVisible"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 410 "SetFillScreenColor"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 500 "InitializeApplicationCopyrightSharedBuffer"
  :args ((in-raw (bytes #x10 8)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 501 "FinalizeApplicationCopyrightSharedBuffer"
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 510 "SetApplicationCopyrightImage"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x45))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 520 "HasApplicationCopyrightImage"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 540 "SetApplicationCopyrightVisible"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 610 "ProcessScreenShotRequest"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 611 "CancelScreenShotRequest"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 612 "FailScreenShotRequest"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 700 "GetScreenImageSlot"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 701 "IsScreenImageEnabled"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 710 "CaptureForegroundLayer"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 711 "CaptureLayer"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 720 "CopyImageFromCaptureBuffer"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 721 "FillScreenImage"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 722 "CopyScreenImage"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 800 "GetFullHdResolution"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 810 "SetDisplayMagnification"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::omm::srv::IDisplayLayerControl" 900 "Cmd900"
  :buffers ((buf0 #x45))
  rc-ok)

;;; ---- pctl (99 commands) [UNVERIFIED] --------------------------------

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

;;; ---- pdm (26 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::pdm::detail::INotifyService" 0 "NotifyAppletEvent"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 2 "NotifyOperationModeChangeEvent"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 3 "NotifyPowerStateChangeEvent"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 4 "NotifyClearAllEvent"
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 5 "NotifyEventForDebug"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 6 "SuspendUserAccountEventService"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 7 "ResumeUserAccountEventService"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 8 "NotifyLibraryAppletEvent"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 9 "Cmd9"
  :args ((in-raw (bytes #x40 8)))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 20 "Cmd20"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 30 "Cmd30"
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::pdm::detail::INotifyService" 100 "Cmd100"
  :args ((in-raw (bytes #x20 8)))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::pdm::detail::INotifyService" 101 "Cmd101"
  :args ((in-raw (bytes #x20 8)))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::pdm::detail::IQueryService" 9 "GetAvailablePlayEventRange"
  :outs ((out-raw (bytes #xc 4)))
  (sysh-zero-out out-raw 12) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 10 "QueryAccountEvent"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 11 "QueryAccountPlayEvent"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 12 "GetAvailableAccountPlayEventRange"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #xc 4)))
  (sysh-zero-out out-raw 12) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 17 "QueryLastPlayTime"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 18 "QueryApplicationPlayStatisticsForSystem"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 19 "QueryApplicationPlayStatisticsByUserAccountIdForSystem"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 30 "Cmd30"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 31 "Cmd31"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 100 "Cmd100"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 110 "Cmd110"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x6) (buf1 #x6) (buf2 #x5))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 118 "Cmd118"
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pdm::detail::IQueryService" 119 "Cmd119"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

;;; ---- pl (20 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 100 "RequestApplicationFunctionAuthorization"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 101 "RequestApplicationFunctionAuthorizationByProcessId"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 102 "RequestApplicationFunctionAuthorizationByApplicationId"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 103 "RefreshApplicationFunctionBlackListDebugRecord"
  rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 104 "RequestApplicationFunctionAuthorizationByProgramId"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 105 "GetFunctionBlackListSystemVersionToAuthorize"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 106 "GetFunctionBlackListVersion"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 107 "RequestApplicationFunctionAuthorizationByApplicationIdAndProgramId"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::pl::detail::IPlatformServiceManagerForSystem" 108 "GetRequiredApplicationVersion"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pl::sharedresource::detail::IPlatformSharedResourceManager" 0 "RequestLoad"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::pl::sharedresource::detail::IPlatformSharedResourceManager" 1 "GetLoadState"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 +pl-loaded+) rc-ok)

(defipc-command "nn::pl::sharedresource::detail::IPlatformSharedResourceManager" 2 "GetSize"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (pl-font-size (wr32 in-raw))) rc-ok)

(defipc-command "nn::pl::sharedresource::detail::IPlatformSharedResourceManager" 3 "GetSharedMemoryAddressOffset"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (pl-font-off (wr32 in-raw))) rc-ok)

(defipc-command "nn::pl::sharedresource::detail::IPlatformSharedResourceManager" 4 "GetSharedMemoryNativeHandle"
  :out-handles ((out-handle0 copy))
  (setq out-handle0 (pl-handle)) (if (= out-handle0 0) rc-out-of-handles rc-ok))

(defipc-command "nn::pl::sharedresource::detail::IPlatformSharedResourceManager" 5 "GetSharedFontInOrderOfPriority"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x6) (buf2 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (let ((n (pl-in-order buf0 buf0-size buf1 buf1-size buf2 buf2-size))) (sysh-zero-out out-raw 8) (out-put out-raw 1 1) (out-put (+ out-raw 4) 4 n) rc-ok))

(defipc-command "nn::pl::sharedresource::detail::IPlatformSharedResourceManager" 6 "GetSharedFontInOrderOfPriorityForSystem"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x6) (buf2 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (let ((n (pl-in-order buf0 buf0-size buf1 buf1-size buf2 buf2-size))) (sysh-zero-out out-raw 8) (out-put out-raw 1 1) (out-put (+ out-raw 4) 4 n) rc-ok))

(defipc-command "nn::pl::sharedresource::detail::IPlatformSharedResourceManager" 2000 "Cmd2000"
  :outs ((out-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  (out-put out-raw 4 +pl-shm-size+) (setq out-handle0 (pl-handle)) (if (= out-handle0 0) rc-out-of-handles rc-ok))

(defipc-command "nn::pl::sharedresource::detail::IPlatformSharedResourceManager" 2010 "Cmd2010"
  :args ((in-raw (bytes #x2 2)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::pl::sharedresource::detail::IPlatformSharedResourceManager" 2020 "Cmd2020"
  :args ((in-raw (bytes #x9 1)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::pl::sharedresource::detail::IPlatformSharedResourceManager" 2100 "IFontService"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::pl::sharedresource::detail::IFontService"))
  (sysmisc-give out-obj0 "nn::pl::sharedresource::detail::IFontService"))

;;; ---- prepo (5 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 30400 "GetStatistics"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 30401 "GetThroughputHistory"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 30500 "GetLastUploadError"
  rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 30600 "GetApplicationUploadSummary"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::prepo::detail::ipc::IPrepoService" 50100 "ReadAllApplicationReportFiles"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

;;; ---- psm (23 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::psm::IPsmServer" 2 "EnableBatteryCharging"
  (setq *si-psm-charging-en* 1) rc-ok)

(defipc-command "nn::psm::IPsmServer" 3 "DisableBatteryCharging"
  (setq *si-psm-charging-en* 0) rc-ok)

(defipc-command "nn::psm::IPsmServer" 8 "EnableEnoughPowerChargeEmulation"
  (setq *si-psm-power-emu* 1) rc-ok)

(defipc-command "nn::psm::IPsmServer" 9 "DisableEnoughPowerChargeEmulation"
  (setq *si-psm-power-emu* 0) rc-ok)

(defipc-command "nn::psm::IPsmServer" 10 "EnableFastBatteryCharging"
  (setq *si-psm-fast-chg* 1) rc-ok)

(defipc-command "nn::psm::IPsmServer" 11 "DisableFastBatteryCharging"
  (setq *si-psm-fast-chg* 0) rc-ok)

(defipc-command "nn::psm::IPsmServer" 13 "GetRawBatteryChargePercentage"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 #x4059000000000000) rc-ok)

(defipc-command "nn::psm::IPsmServer" 15 "GetBatteryAgePercentage"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 #x4059000000000000) rc-ok)

(defipc-command "nn::psm::IPsmServer" 17 "GetBatteryChargeInfoFields"
  :outs ((out-raw (bytes #x54 4)))
  (sysh-zero-out out-raw 84) (out-put out-raw 4 100000) (out-put (+ out-raw 16) 4 1) (out-put (+ out-raw 24) 4 25000) (out-put (+ out-raw 28) 4 4200) rc-ok)

(defipc-command "nn::psm::IPsmServer" 18 "GetBatteryChargeCalibratedEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::psm::IPsmServer" 19 "Cmd19"
  rc-ok)

(defipc-command "nn::psm::IPsmServer" 20 "Cmd20"
  rc-ok)

(defipc-command "nn::psm::IPsmServer" 22 "Cmd22"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::psm::IPsmServer" 23 "Cmd23"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::psm::IPsmServer" 24 "Cmd24"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::psm::IPsmServer" 25 "Cmd25"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::psm::IPsmServer" 26 "Cmd26"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::psm::IPsmServer" 27 "Cmd27"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::psm::IPsmSession" 1 "UnbindStateChangeEvent"
  rc-ok)

(defipc-command "nn::psm::IPsmSession" 2 "SetChargerTypeChangeEventEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::psm::IPsmSession" 3 "SetPowerSupplyChangeEventEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::psm::IPsmSession" 4 "SetBatteryVoltageStateChangeEventEnabled"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::psm::IPsmSession" 5 "Cmd5"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

;;; ---- settings (353 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::settings::IFactorySettingsServer" 0 "GetBluetoothBdAddress"
  :outs ((out-raw (bytes #x6 2)))
  (sysh-zero-out out-raw 6) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 1 "GetConfigurationId1"
  :outs ((out-raw (bytes #x1e 2)))
  (sysh-zero-out out-raw 30) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 2 "GetAccelerometerOffset"
  :outs ((out-raw (bytes #x6 2)))
  (sysh-zero-out out-raw 6) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 3 "GetAccelerometerScale"
  :outs ((out-raw (bytes #x6 2)))
  (sysh-zero-out out-raw 6) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 4 "GetGyroscopeOffset"
  :outs ((out-raw (bytes #x6 2)))
  (sysh-zero-out out-raw 6) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 5 "GetGyroscopeScale"
  :outs ((out-raw (bytes #x6 2)))
  (sysh-zero-out out-raw 6) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 6 "GetWirelessLanMacAddress"
  :outs ((out-raw (bytes #x6 2)))
  (sysh-zero-out out-raw 6) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 7 "GetWirelessLanCountryCodeCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 8 "GetWirelessLanCountryCodes"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 9 "GetSerialNumber"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 10 "SetInitialSystemAppletProgramId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 11 "SetOverlayDispProgramId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 12 "GetBatteryLot"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 14 "GetEciDeviceCertificate"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 15 "GetEticketDeviceCertificate"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 16 "GetSslKey"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 17 "GetSslCertificate"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 18 "GetGameCardKey"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 19 "GetGameCardCertificate"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 20 "GetEciDeviceKey"
  :outs ((out-raw (bytes #x58 8)))
  (sysh-zero-out out-raw 88) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 21 "GetEticketDeviceKey"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 22 "GetSpeakerParameter"
  :outs ((out-raw (bytes #x5a 2)))
  (sysh-zero-out out-raw 90) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 23 "GetLcdVendorId"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 24 "GetEciDeviceCertificate2"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 25 "GetEciDeviceKey2"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 26 "GetAmiiboKey"
  :outs ((out-raw (bytes #x58 8)))
  (sysh-zero-out out-raw 88) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 27 "GetAmiiboEcqvCertificate"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 28 "GetAmiiboEcdsaCertificate"
  :outs ((out-raw (bytes #x74 4)))
  (sysh-zero-out out-raw 116) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 29 "GetAmiiboEcqvBlsKey"
  :outs ((out-raw (bytes #x48 8)))
  (sysh-zero-out out-raw 72) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 30 "GetAmiiboEcqvBlsCertificate"
  :outs ((out-raw (bytes #x24 4)))
  (sysh-zero-out out-raw 36) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 31 "GetAmiiboEcqvBlsRootCertificate"
  :outs ((out-raw (bytes #x94 4)))
  (sysh-zero-out out-raw 148) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 32 "GetUsbTypeCPowerSourceCircuitVersion"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 33 "GetAnalogStickModuleTypeL"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 34 "GetAnalogStickModelParameterL"
  :outs ((out-raw (bytes #x12 2)))
  (sysh-zero-out out-raw 18) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 35 "GetAnalogStickFactoryCalibrationL"
  :outs ((out-raw (bytes #x9 1)))
  (sysh-zero-out out-raw 9) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 36 "GetAnalogStickModuleTypeR"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 37 "GetAnalogStickModelParameterR"
  :outs ((out-raw (bytes #x12 2)))
  (sysh-zero-out out-raw 18) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 38 "GetAnalogStickFactoryCalibrationR"
  :outs ((out-raw (bytes #x9 1)))
  (sysh-zero-out out-raw 9) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 39 "GetConsoleSixAxisSensorModuleType"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 40 "GetConsoleSixAxisSensorHorizontalOffset"
  :outs ((out-raw (bytes #x6 2)))
  (sysh-zero-out out-raw 6) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 41 "GetBatteryVersion"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 42 "GetDeviceId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 43 "GetConsoleSixAxisSensorMountType"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::settings::IFactorySettingsServer" 119 "GetRegionCode"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::IFirmwareDebugSettingsServer" 2 "SetSettingsItemValue"
  :buffers ((buf0 #x19 u8 769) (buf1 #x19 u8 769) (buf2 #x5))
  rc-ok)

(defipc-command "nn::settings::IFirmwareDebugSettingsServer" 3 "ResetSettingsItemValue"
  :buffers ((buf0 #x19 u8 769) (buf1 #x19 u8 769))
  rc-ok)

(defipc-command "nn::settings::IFirmwareDebugSettingsServer" 4 "ISettingsItemKeyIterator"
  :buffers ((buf0 #x19 u8 769))
  :out-objects ((out-obj0 "nn::settings::ISettingsItemKeyIterator"))
  (sysmisc-give out-obj0 "nn::settings::ISettingsItemKeyIterator"))

(defipc-command "nn::settings::IFirmwareDebugSettingsServer" 10 "ReadSettings"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::IFirmwareDebugSettingsServer" 11 "ResetSettings"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::settings::IFirmwareDebugSettingsServer" 20 "SetWebInspectorFlag"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::settings::IFirmwareDebugSettingsServer" 21 "SetAllowedSslHosts"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::IFirmwareDebugSettingsServer" 22 "SetHostFsMountPoint"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::settings::IFirmwareDebugSettingsServer" 23 "SetMemoryUsageRateFlag"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::settings::IFirmwareDebugSettingsServer" 24 "CommitSettings"
  rc-ok)

(defipc-command "nn::settings::IFirmwareDebugSettingsServer" 27 "SetHttpAuthConfigs"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISettingsItemKeyIterator" 0 "GoNext"
  rc-ok)

(defipc-command "nn::settings::ISettingsItemKeyIterator" 1 "GetKeySize"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISettingsItemKeyIterator" 2 "GetKey"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISettingsServer" 10 "GetFirmwareVersionForDebug"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::ISettingsServer" 12 "GetKeyCodeMapByPort"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 0 "SetLanguageCode"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 1 "SetNetworkSettings"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 2 "GetNetworkSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 5 "GetFirmwareVersionDigest"
  :outs ((out-raw (bytes #x40 8)))
  (sysh-zero-out out-raw 64) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 9 "GetBacklightSettings"
  :outs ((out-raw (bytes #x28 8)))
  (sysh-zero-out out-raw 40) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 10 "SetBacklightSettings"
  :args ((in-raw (bytes #x28 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 11 "SetBluetoothDevicesSettings"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 12 "GetBluetoothDevicesSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 13 "GetExternalSteadyClockSourceId"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 14 "SetExternalSteadyClockSourceId"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 15 "GetUserSystemClockContext"
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 16 "SetUserSystemClockContext"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 17 "GetAccountSettings"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-20*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 18 "SetAccountSettings"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-20* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 19 "GetAudioVolume"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 20 "SetAudioVolume"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 21 "GetEulaVersions"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 22 "SetEulaVersions"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 25 "GetConsoleInformationUploadFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-35*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 26 "SetConsoleInformationUploadFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-35* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 27 "GetAutomaticApplicationDownloadFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-24*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 28 "SetAutomaticApplicationDownloadFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-24* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 29 "GetNotificationSettings"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 30 "SetNotificationSettings"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 31 "GetAccountNotificationSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 32 "SetAccountNotificationSettings"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 39 "GetTvSettings"
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 40 "SetTvSettings"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 41 "GetEdid"
  :buffers ((buf0 #x1a))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 42 "SetEdid"
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 43 "GetAudioOutputMode"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 44 "SetAudioOutputMode"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 49 "GetDataDeletionSettings"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *si-kv-36*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 50 "SetDataDeletionSettings"
  :args ((in-raw (bytes #x8 8)))
  (setq *si-kv-36* (wr64 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 51 "GetInitialSystemAppletProgramId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 52 "GetOverlayDispProgramId"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 53 "GetDeviceTimeZoneLocationName"
  :outs ((out-raw (bytes #x24 4)))
  (sysh-zero-out out-raw 36) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 54 "SetDeviceTimeZoneLocationName"
  :args ((in-raw (bytes #x24 4)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 55 "GetWirelessCertificationFileSize"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 56 "GetWirelessCertificationFile"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 57 "SetRegionCode"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 58 "GetNetworkSystemClockContext"
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 59 "SetNetworkSystemClockContext"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 60 "IsUserSystemClockAutomaticCorrectionEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-84*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 61 "SetUserSystemClockAutomaticCorrectionEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-84* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 63 "GetPrimaryAlbumStorage"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-61*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 64 "SetPrimaryAlbumStorage"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-61* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 65 "GetUsb30EnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-81*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 66 "SetUsb30EnableFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-81* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 67 "GetBatteryLot"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 68 "GetSerialNumber"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 69 "GetNfcEnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-set-nfc-en*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 70 "SetNfcEnableFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-set-nfc-en* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 71 "GetSleepSettings"
  :outs ((out-raw (bytes #xc 4)))
  (sysh-zero-out out-raw 12) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 72 "SetSleepSettings"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 73 "GetWirelessLanEnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-85*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 74 "SetWirelessLanEnableFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-85* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 75 "GetInitialLaunchSettings"
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 76 "SetInitialLaunchSettings"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 77 "GetDeviceNickName"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 78 "SetDeviceNickName"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 79 "GetProductModel"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 1) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 80 "GetLdnChannel"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-53*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 81 "SetLdnChannel"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-53* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 82 "AcquireTelemetryDirtyFlagEventHandle"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::settings::ISystemSettingsServer" 83 "GetTelemetryDirtyFlags"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 84 "GetPtmBatteryLot"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 85 "SetPtmBatteryLot"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 86 "GetPtmFuelGaugeParameter"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 87 "SetPtmFuelGaugeParameter"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 88 "GetBluetoothEnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-set-bt-en*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 89 "SetBluetoothEnableFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-set-bt-en* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 92 "GetShutdownRtcValue"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 93 "AcquireFatalDirtyFlagEventHandle"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::settings::ISystemSettingsServer" 94 "GetFatalDirtyFlags"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 95 "GetAutoUpdateEnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-set-auto-upd*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 96 "SetAutoUpdateEnableFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-set-auto-upd* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 97 "GetNxControllerSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 98 "SetNxControllerSettings"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 101 "GetExternalRtcResetFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-40*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 102 "SetExternalRtcResetFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-40* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 103 "GetUsbFullKeyEnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-83*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 104 "SetUsbFullKeyEnableFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-83* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 105 "SetExternalSteadyClockInternalOffset"
  :args ((in-raw (bytes #x8 8)))
  (setq *si-kv-41* (wr64 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 106 "GetExternalSteadyClockInternalOffset"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *si-kv-41*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 107 "GetBacklightSettingsEx"
  :outs ((out-raw (bytes #x2c 4)))
  (sysh-zero-out out-raw 44) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 108 "SetBacklightSettingsEx"
  :args ((in-raw (bytes #x2c 4)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 109 "GetHeadphoneVolumeWarningCount"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-45*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 110 "SetHeadphoneVolumeWarningCount"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-45* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 111 "GetBluetoothAfhEnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-26*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 112 "SetBluetoothAfhEnableFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-26* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 113 "GetBluetoothBoostEnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-27*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 114 "SetBluetoothBoostEnableFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-27* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 115 "GetInRepairProcessEnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-49*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 116 "SetInRepairProcessEnableFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-49* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 117 "GetHeadphoneVolumeUpdateFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-44*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 118 "SetHeadphoneVolumeUpdateFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-44* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 120 "GetPushNotificationActivityModeOnSleep"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-66*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 121 "SetPushNotificationActivityModeOnSleep"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-66* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 122 "GetServiceDiscoveryControlSettings"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-69*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 123 "SetServiceDiscoveryControlSettings"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-69* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 124 "GetErrorReportSharePermission"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-39*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 125 "SetErrorReportSharePermission"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-39* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 126 "GetAppletLaunchFlags"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-22*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 127 "SetAppletLaunchFlags"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-22* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 128 "GetConsoleSixAxisSensorAccelerationBias"
  :outs ((out-raw (bytes #xc 4)))
  (sysh-zero-out out-raw 12) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 129 "SetConsoleSixAxisSensorAccelerationBias"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 130 "GetConsoleSixAxisSensorAngularVelocityBias"
  :outs ((out-raw (bytes #xc 4)))
  (sysh-zero-out out-raw 12) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 131 "SetConsoleSixAxisSensorAngularVelocityBias"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 132 "GetConsoleSixAxisSensorAccelerationGain"
  :outs ((out-raw (bytes #x24 4)))
  (sysh-zero-out out-raw 36) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 133 "SetConsoleSixAxisSensorAccelerationGain"
  :args ((in-raw (bytes #x24 4)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 134 "GetConsoleSixAxisSensorAngularVelocityGain"
  :outs ((out-raw (bytes #x24 4)))
  (sysh-zero-out out-raw 36) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 135 "SetConsoleSixAxisSensorAngularVelocityGain"
  :args ((in-raw (bytes #x24 4)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 138 "GetWebInspectorFlag"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 139 "GetAllowedSslHosts"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 140 "GetHostFsMountPoint"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 141 "GetRequiresRunRepairTimeReviser"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-67*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 142 "SetRequiresRunRepairTimeReviser"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-67* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 143 "SetBlePairingSettings"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 144 "GetBlePairingSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 145 "GetConsoleSixAxisSensorAngularVelocityTimeBias"
  :outs ((out-raw (bytes #xc 4)))
  (sysh-zero-out out-raw 12) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 146 "SetConsoleSixAxisSensorAngularVelocityTimeBias"
  :args ((in-raw (bytes #xc 4)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 147 "GetConsoleSixAxisSensorAngularAcceleration"
  :outs ((out-raw (bytes #x24 4)))
  (sysh-zero-out out-raw 36) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 148 "SetConsoleSixAxisSensorAngularAcceleration"
  :args ((in-raw (bytes #x24 4)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 149 "GetRebootlessSystemUpdateVersion"
  :outs ((out-raw (bytes #x40 8)))
  (sysh-zero-out out-raw 64) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 150 "GetDeviceTimeZoneLocationUpdatedTime"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 151 "SetDeviceTimeZoneLocationUpdatedTime"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 152 "GetUserSystemClockAutomaticCorrectionUpdatedTime"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 153 "SetUserSystemClockAutomaticCorrectionUpdatedTime"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 154 "GetAccountOnlineStorageSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 155 "SetAccountOnlineStorageSettings"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 156 "GetPctlReadyFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-59*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 157 "SetPctlReadyFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-59* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 158 "GetAnalogStickUserCalibrationL"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 159 "SetAnalogStickUserCalibrationL"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 160 "GetAnalogStickUserCalibrationR"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 161 "SetAnalogStickUserCalibrationR"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 162 "GetPtmBatteryVersion"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-63*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 163 "SetPtmBatteryVersion"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-63* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 164 "GetUsb30HostEnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-82*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 165 "SetUsb30HostEnableFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-82* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 166 "GetUsb30DeviceEnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-80*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 167 "SetUsb30DeviceEnableFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-80* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 168 "GetThemeId"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x80 8)))
  (sysh-zero-out out-raw 128) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 169 "SetThemeId"
  :args ((in-raw (bytes #x88 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 170 "GetChineseTraditionalInputMethod"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-32*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 171 "SetChineseTraditionalInputMethod"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-32* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 172 "GetPtmCycleCountReliability"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-64*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 173 "SetPtmCycleCountReliability"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-64* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 174 "GetHomeMenuScheme"
  :outs ((out-raw (bytes #x14 4)))
  (sysh-zero-out out-raw 20) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 175 "GetThemeSettings"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *si-kv-77*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 176 "SetThemeSettings"
  :args ((in-raw (bytes #x8 8)))
  (setq *si-kv-77* (wr64 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 177 "GetThemeKey"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 178 "SetThemeKey"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 179 "GetZoomFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-86*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 180 "SetZoomFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-86* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 181 "GetT"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-71*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 182 "SetT"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-71* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 183 "GetPlatformRegion"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-60*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 184 "SetPlatformRegion"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-60* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 185 "GetHomeMenuSchemeModel"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 186 "GetMemoryUsageRateFlag"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 187 "GetTouchScreenMode"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-79*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 188 "SetTouchScreenMode"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-79* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 189 "GetButtonConfigSettingsFull"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 190 "SetButtonConfigSettingsFull"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 191 "GetButtonConfigSettingsEmbedded"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 192 "SetButtonConfigSettingsEmbedded"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 193 "GetButtonConfigSettingsLeft"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 194 "SetButtonConfigSettingsLeft"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 195 "GetButtonConfigSettingsRight"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 196 "SetButtonConfigSettingsRight"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 197 "GetButtonConfigRegisteredSettingsEmbedded"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 198 "SetButtonConfigRegisteredSettingsEmbedded"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 199 "GetButtonConfigRegisteredSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 200 "SetButtonConfigRegisteredSettings"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 201 "GetFieldTestingFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-42*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 202 "SetFieldTestingFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-42* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 203 "GetPanelCrcMode"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-58*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 204 "SetPanelCrcMode"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-58* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 205 "GetNxControllerSettingsEx"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 206 "SetNxControllerSettingsEx"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 207 "GetHearingProtectionSafeguardFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-46*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 208 "SetHearingProtectionSafeguardFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-46* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 209 "GetHearingProtectionSafeguardRemainingTime"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *si-kv-47*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 210 "SetHearingProtectionSafeguardRemainingTime"
  :args ((in-raw (bytes #x8 8)))
  (setq *si-kv-47* (wr64 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 211 "GetWirelessCertificationHtmlFileSize"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 212 "GetWirelessCertificationHtmlFile"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 213 "GetWirelessCertificationJpegFileSize"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 214 "GetWirelessCertificationJpegFile"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 215 "GetHighContrastFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-48*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 216 "SetHighContrastFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-48* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 217 "GetTextToSpeechFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-73*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 218 "SetTextToSpeechFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-73* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 219 "GetTextMagnificationRatio"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-72*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 220 "SetTextMagnificationRatio"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-72* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 221 "GetForceMonauralOutputFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-43*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 222 "SetForceMonauralOutputFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-43* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 223 "GetUsbAudioVolumeSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 224 "SetUsbAudioVolumeSettings"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 225 "GetTitleIconKeepFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-78*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 226 "SetTitleIconKeepFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-78* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 227 "GetBoldTextFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-29*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 228 "SetBoldTextFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-29* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 229 "GetSpeechToTextFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-70*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 230 "SetSpeechToTextFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-70* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 235 "GetColorFilterType"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-33*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 236 "SetColorFilterType"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-33* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 237 "GetPrioritizedOutputAudioDeviceSettings"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 238 "SetPrioritizedOutputAudioDeviceSettings"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 239 "GetPrioritizedInputAudioDeviceSettings"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *si-kv-62*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 240 "SetPrioritizedInputAudioDeviceSettings"
  :args ((in-raw (bytes #x8 8)))
  (setq *si-kv-62* (wr64 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 241 "GetTextToSpeechVoiceTypeForUi"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-75*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 242 "SetTextToSpeechVoiceTypeForUi"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-75* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 243 "GetLcdFlags"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-52*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 244 "SetLcdFlags"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-52* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 245 "GetTvHdrSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 246 "SetTvHdrSettings"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 247 "IsColorInversionEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-34*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 248 "SetColorInversionEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-34* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 249 "GetKeyRemapEnableFlagOnQuickSettings"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-51*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 250 "SetKeyRemapEnableFlagOnQuickSettings"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-51* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 251 "GetAccountIdentificationSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 252 "SetAccountIdentificationSettings"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 253 "GetDeviceLockPinCodeLength"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 254 "GetDeviceLockPinCode"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 255 "SetDeviceLockPinCode"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 256 "GetDeviceLockEnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 257 "GetDeviceLockStartPenaltyTime"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *si-kv-38*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 258 "SetDeviceLockStartPenaltyTime"
  :args ((in-raw (bytes #x8 8)))
  (setq *si-kv-38* (wr64 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 259 "GetDeviceLockErrorCount"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-37*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 260 "SetDeviceLockErrorCount"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-37* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 261 "GetBatteryCareModeEnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-25*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 262 "SetBatteryCareModeEnableFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-25* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 263 "AcquireVphymDirtyFlagEventHandle"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::settings::ISystemSettingsServer" 264 "GetVphymDirtyFlags"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 265 "GetInitialLaunchSettings_265"
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 266 "SetInitialLaunchSettings_266"
  :args ((in-raw (bytes #x30 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 267 "GetManufacturingTimeStamp"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 268 "SetManufacturingTimeStamp"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 269 "GetInputNoiseReductionForCommunicationFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-50*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 270 "SetInputNoiseReductionForCommunicationFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-50* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 271 "GetChatTranscriptionSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 272 "SetChatTranscriptionSettings"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 273 "GetBuiltInMicrophoneGain"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-30*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 274 "SetBuiltInMicrophoneGain"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-30* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 275 "GetBuiltInMicrophoneJackGain"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-31*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 276 "SetBuiltInMicrophoneJackGain"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-31* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 277 "GetUsbAudioInputDeviceGainSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 278 "SetUsbAudioInputDeviceGainSettings"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 279 "SetBluetoothStackFlag"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 280 "SetHidDebugOcdUsbFlag"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 281 "SetHidDebugRailFlag"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 282 "ConvertToProductModel"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 283 "ConvertToProductModelName"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 284 "GetSaveDataPurgedForRepairFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-68*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 285 "SetSaveDataPurgedForRepairFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-68* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 286 "GetAppletParameterSet"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 287 "SetAppletParameterSet"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 288 "BindChatTranscriptionSettingsChangedEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::settings::ISystemSettingsServer" 289 "GetDefaultAccountIdentificationFlagSet"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 290 "GetMouseEnableFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *si-kv-54*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 291 "SetMouseEnableFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *si-kv-54* (wr8 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 292 "GetTextToSpeechVoiceVolume"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-76*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 293 "SetTextToSpeechVoiceVolume"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-76* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 294 "GetTextToSpeechVoiceSpeed"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-74*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 295 "SetTextToSpeechVoiceSpeed"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-74* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 296 "GetSleepSettingsEx"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 297 "SetSleepSettingsEx"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 298 "GetMousePointerSpeedScale"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-55*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 299 "SetMousePointerSpeedScale"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-55* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 300 "AcquirePushNotificationDirtyFlagEventHandle"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::settings::ISystemSettingsServer" 301 "GetPushNotificationDirtyFlags"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 302 "GetTvHdrSettingsEx"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 303 "SetTvHdrSettingsEx"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 304 "GetOunceProControllerMicrophoneJackGain"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-57*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 305 "SetOunceProControllerMicrophoneJackGain"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-57* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 306 "GetPinCodeReregistrationGuideAccounts"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 307 "SetPinCodeReregistrationGuideAccounts"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 308 "GetChatTranscriptionSettings_308"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 309 "SetChatTranscriptionSettings_309"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 310 "GetDeviceLockPinCodeLsbParity"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 311 "VerifyDeviceLockPinCode"
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 312 "GetDeviceLockVeificationForbiddenFlag"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 315 "GetHttpAuthConfigs"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 319 "GetAccountUserSettings"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 320 "SetAccountUserSettings"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 321 "GetDefaultAccountUserSettings"
  :outs ((out-raw (bytes #x40 8)))
  (sysh-zero-out out-raw 64) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 324 "GetPtmQhClearCount"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-65*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 325 "SetPtmQhClearCount"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-65* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 326 "GetAirPlaneModeRestoreFlagSet"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-21*) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 327 "SetAirPlaneModeRestoreFlagSet"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-21* (wr32 in-raw)) rc-ok)

(defipc-command "nn::settings::ISystemSettingsServer" 328 "DeleteSettingsPerAccount"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

;;; ---- spl (104 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::spl::detail::ICryptoInterface" 0 "GetConfig"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 1 "ModularExponentiate"
  :buffers ((buf0 #xa) (buf1 #x9) (buf2 #x9) (buf3 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 2 "GenerateAesKek"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 3 "LoadAesKey"
  :args ((in-raw (bytes #x24 4)))
  rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 4 "GenerateAesKey"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 5 "SetConfig"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 7 "GenerateRandomBytes"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 11 "IsDevelopment"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 14 "DecryptAesKey"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 15 "ComputeCtr"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x46) (buf1 #x45))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 16 "ComputeCmac"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 21 "AllocateAesKeySlot"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 22 "DeallocateAesKeySlot"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 23 "GetAesKeySlotAvailableEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::spl::detail::ICryptoInterface" 24 "SetBootReason"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-87* (wr32 in-raw)) rc-ok)

(defipc-command "nn::spl::detail::ICryptoInterface" 25 "GetBootReason"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-87*) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 0 "GetConfig"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 1 "ModularExponentiate"
  :buffers ((buf0 #xa) (buf1 #x9) (buf2 #x9) (buf3 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 2 "GenerateAesKek"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 3 "LoadAesKey"
  :args ((in-raw (bytes #x24 4)))
  rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 4 "GenerateAesKey"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 5 "SetConfig"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 7 "GenerateRandomBytes"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 11 "IsDevelopment"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 13 "DecryptDeviceUniqueData"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #xa) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 14 "DecryptAesKey"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 15 "ComputeCtr"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x46) (buf1 #x45))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 16 "ComputeCmac"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 17 "LoadEsDeviceKey"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 18 "PrepareEsTitleKey"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9) (buf1 #x9) (buf2 #x9))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 20 "PrepareCommonEsTitleKey"
  :args ((in-raw (bytes #x14 4)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 21 "AllocateAesKeySlot"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 22 "DeallocateAesKeySlot"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 23 "GetAesKeySlotAvailableEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::spl::detail::IEsInterface" 24 "SetBootReason"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-88* (wr32 in-raw)) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 25 "GetBootReason"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-88*) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 28 "DecryptAndStoreDrmDeviceCertKey"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 29 "ModularExponentiateWithDrmDeviceCertKey"
  :buffers ((buf0 #xa) (buf1 #x9) (buf2 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 31 "PrepareEsArchiveKey"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9) (buf1 #x9) (buf2 #x9))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 32 "LoadPreparedAesKey"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::spl::detail::IEsInterface" 33 "Cmd33"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9) (buf1 #x9) (buf2 #x9))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 0 "GetConfig"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 1 "ModularExponentiate"
  :buffers ((buf0 #xa) (buf1 #x9) (buf2 #x9) (buf3 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 2 "GenerateAesKek"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 3 "LoadAesKey"
  :args ((in-raw (bytes #x24 4)))
  rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 4 "GenerateAesKey"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 5 "SetConfig"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 7 "GenerateRandomBytes"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 9 "DecryptAndStoreGcKey"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 10 "DecryptGcMessage"
  :buffers ((buf0 #xa) (buf1 #x9) (buf2 #x9) (buf3 #x9))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 11 "IsDevelopment"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 12 "GenerateSpecificAesKey"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 14 "DecryptAesKey"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 15 "ComputeCtr"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x46) (buf1 #x45))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 16 "ComputeCmac"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 19 "LoadPreparedAesKey"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 21 "AllocateAesKeySlot"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 22 "DeallocateAesKeySlot"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 23 "GetAesKeySlotAvailableEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::spl::detail::IFsInterface" 24 "SetBootReason"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-89* (wr32 in-raw)) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 25 "GetBootReason"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-89*) rc-ok)

(defipc-command "nn::spl::detail::IFsInterface" 31 "GetPackage2Hash"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IGeneralInterface" 1 "ModularExponentiate"
  :buffers ((buf0 #xa) (buf1 #x9) (buf2 #x9) (buf3 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IGeneralInterface" 5 "SetConfig"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::spl::detail::IGeneralInterface" 11 "IsDevelopment"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::spl::detail::IGeneralInterface" 24 "SetBootReason"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-90* (wr32 in-raw)) rc-ok)

(defipc-command "nn::spl::detail::IGeneralInterface" 25 "GetBootReason"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-90*) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 0 "GetConfig"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 1 "ModularExponentiate"
  :buffers ((buf0 #xa) (buf1 #x9) (buf2 #x9) (buf3 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 2 "GenerateAesKek"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 3 "LoadAesKey"
  :args ((in-raw (bytes #x24 4)))
  rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 4 "GenerateAesKey"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 5 "SetConfig"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 7 "GenerateRandomBytes"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 11 "IsDevelopment"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 13 "DecryptDeviceUniqueData"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #xa) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 14 "DecryptAesKey"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 15 "ComputeCtr"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x46) (buf1 #x45))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 16 "ComputeCmac"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 21 "AllocateAesKeySlot"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 22 "DeallocateAesKeySlot"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 23 "GetAesKeySlotAvailableEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::spl::detail::IManuInterface" 24 "SetBootReason"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-91* (wr32 in-raw)) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 25 "GetBootReason"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-91*) rc-ok)

(defipc-command "nn::spl::detail::IManuInterface" 30 "ReencryptDeviceUniqueData"
  :args ((in-raw (bytes #x44 4)))
  :buffers ((buf0 #xa) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 0 "GetConfig"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 1 "ModularExponentiate"
  :buffers ((buf0 #xa) (buf1 #x9) (buf2 #x9) (buf3 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 2 "GenerateAesKek"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 3 "LoadAesKey"
  :args ((in-raw (bytes #x24 4)))
  rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 4 "GenerateAesKey"
  :args ((in-raw (bytes #x20 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 5 "SetConfig"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 7 "GenerateRandomBytes"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 11 "IsDevelopment"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 13 "DecryptDeviceUniqueData"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #xa) (buf1 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 14 "DecryptAesKey"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 15 "ComputeCtr"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x46) (buf1 #x45))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 16 "ComputeCmac"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 21 "AllocateAesKeySlot"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 22 "DeallocateAesKeySlot"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 23 "GetAesKeySlotAvailableEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::spl::detail::ISslInterface" 24 "SetBootReason"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-92* (wr32 in-raw)) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 25 "GetBootReason"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-92*) rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 26 "DecryptAndStoreSslClientCertKey"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::spl::detail::ISslInterface" 27 "ModularExponentiateWithSslClientCertKey"
  :buffers ((buf0 #xa) (buf1 #x9) (buf2 #x9))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

;;; ---- srepo (29 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 10200 "SaveReportForAntiPiracy"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x9) (buf1 #x5))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 10201 "SaveReportWithUserForAntiPiracy"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x9) (buf1 #x5))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11000 "NotifyUserList"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11001 "NotifyUserDeleted"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11002 "NotifyUserRegistered"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11005 "NotifyUserClosedWithApplicationId"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11006 "NotifyUserOpenedWithApplicationId"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11100 "NotifyCompletedNetworkRequestChanged"
  :args ((in-raw (bytes #x2 2)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11200 "NotifyFriendPresenceChanged"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11300 "NotifyNotificationConnectivityChanged"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11400 "NotifyDeviceOperationModeChanged"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11500 "NotifySystemPowerStateChanged"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11600 "NotifyAppletLaunched"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11601 "NotifyAppletExited"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11602 "NotifyForegroundAppletChanged"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11700 "NotifyControllerCountChanged"
  :args ((in-raw (bytes #x3 1)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11800 "NotifyAudioInStarted"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11801 "NotifyAudioInStopped"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11810 "NotifyLaunchApplicationStorage"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 11811 "NotifyApplicationRightsInfo"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 13000 "GetSyslogLogger"
  :outs ((out-raw (bytes #xc 4)))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::srepo::detail::ipc::ISyslogLogger"))
  (sysh-zero-out out-raw 12) (si-seq (sysmisc-event out-handle0 0) (sysmisc-give out-obj0 "nn::srepo::detail::ipc::ISyslogLogger")))

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 20100 "PopReport"
  :buffers ((buf0 #xa) (buf1 #x6))
  :outs ((out-raw (bytes #x38 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 56) rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 20300 "Shutdown"
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 20400 "PopLostByBufferShortageInfo"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 20401 "GetBufferUsageInfo"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 20402 "SetDurationReportChatteringDetectionThreshold"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 20500 "GetWatchdogStatistics"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISrepoService" 20600 "NotifyForegroundTransmissionResult"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::srepo::detail::ipc::ISyslogLogger" 0 "ReallocateBuffer"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

;;; ---- timesrv (10 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::timesrv::detail::service::ISteadyClockAlarm" 10 "CreateWakeLock"
  :out-objects ((out-obj0 "nn::psc::sf::IPmStateLock"))
  (sysmisc-give out-obj0 "nn::psc::sf::IPmStateLock"))

(defipc-command "nn::timesrv::detail::service::ISteadyClockAlarm" 11 "DestroyWakeLock"
  rc-ok)

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 10 "SetupStandardSteadyClockCore"
  :args ((in-raw (bytes #x30 8)))
  rc-ok)

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 11 "SetupStandardLocalSystemClockCore"
  :args ((in-raw (bytes #x28 8)))
  rc-ok)

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 12 "SetupStandardNetworkSystemClockCore"
  :args ((in-raw (bytes #x28 8)))
  rc-ok)

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 13 "SetupStandardUserSystemClockCore"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 14 "SetupTimeZoneServiceCore"
  :args ((in-raw (bytes #x50 8)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::timesrv::detail::service::ITimeServiceManager" 15 "SetupEphemeralNetworkSystemClockCore"
  rc-ok)

(defipc-command "nn::timesrv::detail::service::ITimeZoneService" 7 "SetDeviceLocationNameWithTimeZoneRule"
  :args ((in-raw (bytes #x24 4)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::timesrv::detail::service::ITimeZoneService" 8 "ParseTimeZoneBinary"
  :buffers ((buf0 #x16) (buf1 #x21))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

;;; ---- usb (90 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::usb::ds::IDsEndpoint" 0 "PostBufferAsync"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::ds::IDsEndpoint" 1 "Cancel"
  rc-ok)

(defipc-command "nn::usb::ds::IDsEndpoint" 2 "GetCompletionEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::usb::ds::IDsEndpoint" 3 "GetUrbReport"
  :outs ((out-raw (bytes #x84 4)))
  (sysh-zero-out out-raw 132) rc-ok)

(defipc-command "nn::usb::ds::IDsEndpoint" 4 "Stall"
  rc-ok)

(defipc-command "nn::usb::ds::IDsEndpoint" 5 "SetZlt"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::usb::ds::IDsEndpoint" 6 "IsStalled"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::usb::ds::IDsEndpoint" 7 "GetStallClearedEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::usb::ds::IDsInterface" 0 "RegisterEndpoint"
  :args ((in-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::usb::ds::IDsEndpoint"))
  (sysmisc-give out-obj0 "nn::usb::ds::IDsEndpoint"))

(defipc-command "nn::usb::ds::IDsInterface" 1 "GetSetupEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::usb::ds::IDsInterface" 2 "GetSetupPacket"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::usb::ds::IDsInterface" 3 "CtrlInAsync"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::ds::IDsInterface" 4 "CtrlOutAsync"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::ds::IDsInterface" 5 "GetCtrlInCompletionEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::usb::ds::IDsInterface" 6 "GetCtrlInUrbReport"
  :outs ((out-raw (bytes #x84 4)))
  (sysh-zero-out out-raw 132) rc-ok)

(defipc-command "nn::usb::ds::IDsInterface" 7 "GetCtrlOutCompletionEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::usb::ds::IDsInterface" 8 "GetCtrlOutUrbReport"
  :outs ((out-raw (bytes #x84 4)))
  (sysh-zero-out out-raw 132) rc-ok)

(defipc-command "nn::usb::ds::IDsInterface" 9 "CtrlStall"
  rc-ok)

(defipc-command "nn::usb::ds::IDsInterface" 10 "AppendConfigurationData"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::usb::ds::IDsInterface" 11 "SetGuid"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::usb::ds::IDsInterface" 12 "RegisterTransferMemory"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::usb::ds::IDsRootSession" 0 "CreateDsService"
  :out-objects ((out-obj0 "nn::usb::ds::IDsService"))
  (sysmisc-give out-obj0 "nn::usb::ds::IDsService"))

(defipc-command "nn::usb::ds::IDsService" 0 "Initialize"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::usb::ds::IDsService" 1 "RegisterInterface"
  :args ((in-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::usb::ds::IDsInterface"))
  (sysmisc-give out-obj0 "nn::usb::ds::IDsInterface"))

(defipc-command "nn::usb::ds::IDsService" 2 "GetStateChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::usb::ds::IDsService" 3 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::ds::IDsService" 4 "ClearDeviceData"
  rc-ok)

(defipc-command "nn::usb::ds::IDsService" 5 "AddUsbStringDescriptor"
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::usb::ds::IDsService" 6 "DeleteUsbStringDescriptor"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::usb::ds::IDsService" 7 "SetUsbDeviceDescriptor"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::usb::ds::IDsService" 8 "SetBinaryObjectStore"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::usb::ds::IDsService" 9 "EnableDevice"
  rc-ok)

(defipc-command "nn::usb::ds::IDsService" 10 "DisableDevice"
  rc-ok)

(defipc-command "nn::usb::ds::IDsService" 11 "GetSpeed"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::hs::IClientEpSession" 0 "ReOpen"
  rc-ok)

(defipc-command "nn::usb::hs::IClientEpSession" 1 "Close"
  rc-ok)

(defipc-command "nn::usb::hs::IClientEpSession" 2 "GetCompletionEvent_2"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::usb::hs::IClientEpSession" 3 "PopulateRing"
  rc-ok)

(defipc-command "nn::usb::hs::IClientEpSession" 4 "PostBufferAsync_2"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::hs::IClientEpSession" 5 "GetXferReport"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::hs::IClientEpSession" 6 "BatchBufferAsync"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x21))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::hs::IClientEpSession" 7 "CreateSmmuSpace"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::usb::hs::IClientEpSession" 8 "ShareReportRing"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::usb::hs::IClientIfSession" 0 "GetStateChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::usb::hs::IClientIfSession" 1 "SetInterface"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::usb::hs::IClientIfSession" 2 "GetInterface"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::usb::hs::IClientIfSession" 3 "GetAlternateInterface"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::usb::hs::IClientIfSession" 4 "GetCurrentFrame"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::hs::IClientIfSession" 5 "CtrlXferAsync"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::usb::hs::IClientIfSession" 6 "GetCtrlXferCompletionEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::usb::hs::IClientIfSession" 7 "GetCtrlXferReport"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::usb::hs::IClientIfSession" 8 "ResetDevice"
  rc-ok)

(defipc-command "nn::usb::hs::IClientIfSession" 9 "OpenUsbEp"
  :args ((in-raw (bytes #x14 4)))
  :outs ((out-raw (bytes #x7 1)))
  :out-objects ((out-obj0 "nn::usb::hs::IClientEpSession"))
  (sysh-zero-out out-raw 7) (sysmisc-give out-obj0 "nn::usb::hs::IClientEpSession"))

(defipc-command "nn::usb::hs::IClientRootSession" 0 "BindClientProcess_2"
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::usb::hs::IClientRootSession" 1 "QueryAllInterfaces"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::hs::IClientRootSession" 2 "QueryAvailableInterfaces"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::hs::IClientRootSession" 3 "QueryAcquiredInterfaces"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::hs::IClientRootSession" 4 "CreateInterfaceAvailableEvent"
  :args ((in-raw (bytes #x12 2)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::usb::hs::IClientRootSession" 5 "DestroyInterfaceAvailableEvent"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::usb::hs::IClientRootSession" 6 "GetInterfaceStateChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::usb::hs::IClientRootSession" 7 "AcquireUsbIf"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6) (buf1 #x6))
  :out-objects ((out-obj0 "nn::usb::hs::IClientIfSession"))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysmisc-give out-obj0 "nn::usb::hs::IClientIfSession"))

(defipc-command "nn::usb::hs::IClientRootSession" 8 "SetTestMode"
  :args ((in-raw (bytes #xc 4)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdCradleManager" 0 "OpenCradleSession"
  :out-objects ((out-obj0 "nn::usb::pd::detail::IPdCradleSession"))
  (sysmisc-give out-obj0 "nn::usb::pd::detail::IPdCradleSession"))

(defipc-command "nn::usb::pd::detail::IPdCradleSession" 0 "SetCradleVdo"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::usb::pd::detail::IPdCradleSession" 1 "GetCradleVdo"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdCradleSession" 2 "ResetCradleUsbHub"
  rc-ok)

(defipc-command "nn::usb::pd::detail::IPdCradleSession" 3 "GetHostPdcFirmwareType"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdCradleSession" 4 "GetHostPdcFirmwareRevision"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdCradleSession" 5 "GetHostPdcManufactureId"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdCradleSession" 6 "GetHostPdcDeviceId"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdCradleSession" 7 "EnableCradleRecovery"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdCradleSession" 8 "DisableCradleRecovery"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdManager" 0 "OpenSession"
  :out-objects ((out-obj0 "nn::usb::pd::detail::IPdSession"))
  (sysmisc-give out-obj0 "nn::usb::pd::detail::IPdSession"))

(defipc-command "nn::usb::pd::detail::IPdSession" 0 "BindNoticeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::usb::pd::detail::IPdSession" 1 "UnbindNoticeEvent"
  rc-ok)

(defipc-command "nn::usb::pd::detail::IPdSession" 2 "GetStatus"
  :outs ((out-raw (bytes #x14 4)))
  (sysh-zero-out out-raw 20) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdSession" 3 "GetNotice"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::pd::detail::IPdSession" 4 "EnablePowerRequestNotice"
  rc-ok)

(defipc-command "nn::usb::pd::detail::IPdSession" 5 "DisablePowerRequestNotice"
  rc-ok)

(defipc-command "nn::usb::pd::detail::IPdSession" 6 "ReplyPowerRequest"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::usb::pm::IPmMainService" 0 "GetPowerEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::usb::pm::IPmMainService" 1 "GetPowerState"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::usb::pm::IPmMainService" 2 "GetDataEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::usb::pm::IPmMainService" 3 "GetDataRole"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::pm::IPmMainService" 4 "SetDiagData"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::usb::pm::IPmMainService" 5 "GetDiagData"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::pm::IPmObserverService" 0 "GetTopologyChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::usb::pm::IPmObserverService" 1 "GetFlattenedTopology"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::usb::qdb::IQdbManager" 0 "ImportQuirkDevices"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::usb::qdb::IQdbManager" 1 "HasQuirk"
  :args ((in-raw (bytes #x6 2)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

;;; ---- visrv (80 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::visrv::sf::IApplicationDisplayService" 2103 "Cmd2103"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 200 "AllocateProcessHeapBlock"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 201 "FreeProcessHeapBlock"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2050 "CreateIndirectLayer"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2051 "DestroyIndirectLayer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2052 "CreateIndirectProducerEndPoint"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2053 "DestroyIndirectProducerEndPoint"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2054 "CreateIndirectConsumerEndPoint"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2055 "DestroyIndirectConsumerEndPoint"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2060 "CreateWatermarkCompositor"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2062 "SetWatermarkText"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2063 "SetWatermarkLayerStacks"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 2501 "GetCompositorErrorInfo"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x16))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 4201 "SetDisplayAlpha"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 4203 "SetDisplayLayerStack"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 4205 "SetDisplayPowerState"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 4206 "SetDefaultDisplay"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 4207 "ResetDisplayPanel"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 4208 "SetDisplayFatalErrorEnabled"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 4300 "GetInternalPanelId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x3 1)))
  (sysh-zero-out out-raw 3) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6003 "SetLayerConfig"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6004 "AttachLayerPresentationTracer"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6005 "DetachLayerPresentationTracer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6006 "StartLayerPresentationRecording"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6007 "StopLayerPresentationRecording"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6008 "StartLayerPresentationFenceWait"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6009 "StopLayerPresentationFenceWait"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6011 "EnableLayerAutoClearTransitionBuffer"
  :args ((in-raw (bytes #x30 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6012 "DisableLayerAutoClearTransitionBuffer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6013 "SetLayerOpacity"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6014 "AttachLayerWatermarkCompositor"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 6015 "DetachLayerWatermarkCompositor"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 7000 "SetContentVisibility"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8000 "SetConductorLayer"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8001 "SetTimestampTracking"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8100 "SetIndirectProducerFlipOffset"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8200 "CreateSharedBufferStaticStorage"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8201 "CreateSharedBufferTransferMemory"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  :handles ((handle0 copy))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8202 "DestroySharedBuffer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8203 "BindSharedLowLevelLayerToManagedLayer"
  :args ((pid pid) (in-raw (bytes #x48 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8204 "BindSharedLowLevelLayerToIndirectLayer"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8207 "UnbindSharedLowLevelLayer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8208 "ConnectSharedLowLevelLayerToSharedBuffer"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8209 "DisconnectSharedLowLevelLayerFromSharedBuffer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8210 "CreateSharedLayer"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8211 "DestroySharedLayer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8216 "AttachSharedLayerToLowLevelLayer"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8217 "ForceDetachSharedLayerFromLowLevelLayer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8218 "StartDetachSharedLayerFromLowLevelLayer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8219 "FinishDetachSharedLayerFromLowLevelLayer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8223 "RegisterSharedBufferImporterAruid"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8224 "UnregisterSharedBufferImporterAruid"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8227 "CreateSharedBufferProcessHeap"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8228 "GetSharedLayerLayerStacks"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8229 "SetSharedLayerLayerStacks"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8291 "PresentDetachedSharedFrameBufferToLowLevelLayer"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8292 "FillDetachedSharedFrameBufferColor"
  :args ((in-raw (bytes #x28 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8293 "GetDetachedSharedFrameBufferImage"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8294 "SetDetachedSharedFrameBufferImage"
  :args ((in-raw (bytes #x28 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8295 "CopyDetachedSharedFrameBufferImage"
  :args ((in-raw (bytes #x38 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8296 "SetDetachedSharedFrameBufferSubImage"
  :args ((in-raw (bytes #x38 8)))
  :buffers ((buf0 #x45))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8297 "GetSharedFrameBufferContentParameter"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::visrv::sf::IManagerDisplayService" 8298 "ExpandStartupLogoOnSharedFrameBuffer"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerRootService" 100 "PrepareFatal"
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerRootService" 101 "ShowFatal"
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerRootService" 102 "DrawFatalRectangle"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::visrv::sf::IManagerRootService" 103 "DrawFatalText32"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3001 "ListDisplayRgbRanges"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3002 "ListDisplayContentTypes"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 3218 "SetDisplayCrcMode"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 6013 "GetLayerPresentationSubmissionTimestamps"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8225 "GetSharedBufferMemoryHandleId"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x16))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8250 "OpenSharedLayer"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8251 "CloseSharedLayer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8252 "ConnectSharedLayer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8253 "DisconnectSharedLayer"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8254 "AcquireSharedFrameBuffer"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x40 8)))
  (sysh-zero-out out-raw 64) rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8255 "PresentSharedFrameBuffer"
  :args ((in-raw (bytes #x50 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8257 "FillSharedFrameBufferColor"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::visrv::sf::ISystemDisplayService" 8258 "CancelSharedFrameBuffer"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

;;; ---- wlan (84 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::wlan::detail::IGeneralServiceCreator" 0 "CreateWirelessCommunicationService"
  :out-objects ((out-obj0 "nn::wlan::detail::IWirelessCommunicationService"))
  (sysmisc-give out-obj0 "nn::wlan::detail::IWirelessCommunicationService"))

(defipc-command "nn::wlan::detail::IPrivateServiceCreator" 0 "CreateWirelessCommunicationService"
  :out-objects ((out-obj0 "nn::wlan::detail::IWirelessCommunicationService"))
  (sysmisc-give out-obj0 "nn::wlan::detail::IWirelessCommunicationService"))

(defipc-command "nn::wlan::detail::IPrivateServiceCreator" 1 "CreatePrivateWirelessCommunicationService"
  :out-objects ((out-obj0 "nn::wlan::detail::IPrivateWirelessCommunicationService"))
  (sysmisc-give out-obj0 "nn::wlan::detail::IPrivateWirelessCommunicationService"))

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 0 "GetFwVersion"
  :buffers ((buf0 #xa))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 2 "ScanWithScanTime"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 3 "GetWakeupReasonRaw"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 6 "GetWowlStats"
  :outs ((out-raw (bytes #x5c 4)))
  (sysh-zero-out out-raw 92) rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 7 "ClearWowlStats"
  :args ((in-raw (bytes #x2 2)))
  rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 9 "GetChannelStats"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 10 "SetCalibrationTriggerOnScan"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 11 "SetMacAddress"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 12 "CreateBssNoChannelLimit"
  :buffers ((buf0 #x19 u8 769))
  :outs ((out-raw (bytes #x32 2)))
  (sysh-zero-out out-raw 50) rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 13 "EnableTsfTimerFunction"
  rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 14 "DisableTsfTimerFunction"
  rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 15 "GetDeltaTimeBetweenSystemAndTsf"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 16 "InitializeWlanProcess"
  rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 17 "FinalizeWlanProcess"
  rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 18 "ExecWpaCommand"
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::wlan::detail::IPrivateWirelessCommunicationService" 19 "SwitchWlanDevice"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 0 "OpenCommunication"
  :args ((in-raw (bytes #x3 1)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 1 "CloseCommunication"
  :args ((in-raw (bytes #x3 1)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 10 "PutActionFrame"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 11 "GetActionFrame"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 12 "CancelGetActionFrame"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 13 "CreateRxEntryForActionFrame"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 14 "DeleteRxEntryForActionFrame"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 20 "SetActionFrameBssidFilter"
  :args ((in-raw (bytes #x6 2)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 21 "DeleteActionFrameBssidFilter"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 30 "GetState"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 31 "GetCommunicationSetting"
  :outs ((out-raw (bytes #x3 1)))
  (sysh-zero-out out-raw 3) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 32 "GetStationStatus"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 33 "GetMacAddress"
  :outs ((out-raw (bytes #x6 2)))
  (sysh-zero-out out-raw 6) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 40 "PutFrame"
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 41 "GetFrame"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 42 "CancelGetFrame"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 43 "CreateRxEntry"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x9))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 44 "DeleteRxEntry"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 45 "AddEthertypeToRxEntry"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 46 "DeleteEthertypeFromRxEntry"
  :args ((in-raw (bytes #x2 2)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 47 "AddMatchingDataToRxEntry"
  :args ((in-raw (bytes #x1c 4)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 48 "DeleteMatchingDataFromRxEntry"
  :args ((in-raw (bytes #x1c 4)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 50 "AddVendorSpecificIe"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 51 "DeleteVendorSpecificIe"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 60 "Scan"
  :buffers ((buf0 #x19 u8 769))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 61 "StopScan"
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 62 "GetScanCompleteEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 63 "GetScanResults"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 70 "RegisterSharedMemory"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy) (handle1 copy) (handle2 copy) (handle3 copy) (handle4 copy))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 71 "UnregisterSharedMemory"
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 72 "EnableSharedMemory"
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 80 "RequestSleep"
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 81 "RequestWakeUp"
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 90 "CreateBss"
  :buffers ((buf0 #x19 u8 769))
  :outs ((out-raw (bytes #x32 2)))
  (sysh-zero-out out-raw 50) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 91 "DestroyBss"
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 92 "Deauthenticate"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 93 "GetStationConnectionEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 94 "GetAllowedChannels"
  :buffers ((buf0 #xa))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 95 "SetActionFrameWithBeacon"
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 96 "StopActionFrameWithBeacon"
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 97 "SetMaxAssociationNumber"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 98 "SetShortGiSupport"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 100 "Connect"
  :args ((in-raw (bytes #x7c 4)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 101 "GetConnectionEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 102 "CancelConnect"
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 103 "Disconnect"
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 104 "GetConnectionCompleteEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 105 "GetConnectionStatus"
  :outs ((out-raw (bytes #x32 2)))
  (sysh-zero-out out-raw 50) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 106 "GetRssiAndSignalLevel"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 107 "SetMulticastFilter"
  :args ((in-raw (bytes #x31 1)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 108 "SetPowerSaveMode"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 109 "Cmd109"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 110 "GetWakeupReason"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 111 "SetTcpSessionInformation"
  :args ((in-raw (bytes #x40 8)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 112 "RemoveTcpSessionInformation"
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 113 "SetWowlDelayedWakeTime"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 120 "Cmd120"
  :outs ((out-raw (bytes #x2c 4)))
  (sysh-zero-out out-raw 44) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 130 "Cmd130"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 140 "Cmd140"
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 200 "SetTxPower"
  :args ((in-raw (bytes #x4 4)))
  (setq *si-kv-93* (wr32 in-raw)) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 201 "ResetTxPower"
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 202 "GetTxPower"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *si-kv-93*) rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 203 "RequestIfUpDown"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 204 "Cmd204"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::wlan::detail::IWirelessCommunicationService" 900 "Cmd900"
  rc-ok)
