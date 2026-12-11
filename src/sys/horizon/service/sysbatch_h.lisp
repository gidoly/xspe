;;;; sysbatch_h.lisp - Batch H promoted Horizon IPC system services across nx and ounce.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: HLE state and offline/default responses across 21 service families promoted from service/stubs.

(in-package :sys.horizon.service)

;;; ---- shared state -------------------------------------------------------------------------------

(declaim (type (unsigned-byte 8) *sh-lbl-vr-on* *sh-nsd-chg-disabled* *sh-nsd-env-type*
               *sh-irs-active* *sh-irs-proc-run* *sh-pm-maint* *sh-pow-alert-en* *sh-pow-hiz*
               *sh-pow-wd-en* *sh-hshl-bridge-pwr* *sh-nfc-sys-en* *sh-nifm-sleep*
               *sh-nifm-req-prio* *sh-lr-enabled*)
         (type (unsigned-byte 16) *sh-notif-alarm-id* *sh-ldn-chan* *sh-ldn-txpwr*
               *sh-anif-mru* *sh-anif-mtu*)
         (type (unsigned-byte 32) *sh-lbl-als* *sh-lbl-delay0* *sh-lbl-delay1*
               *sh-lbl-map0* *sh-lbl-map1* *sh-lbl-map2*
               *sh-lbl-amap0* *sh-lbl-amap1* *sh-lbl-amap2* *sh-lbl-vr-bright*
               *sh-irs-func* *sh-pow-alert-st* *sh-pow-chg-type* *sh-pow-chg-cur*
               *sh-pow-chg-volt* *sh-pow-vbat* *sh-hshl-pct* *sh-hshl-raw-pct*
               *sh-hshl-chg-type* *sh-hshl-volt-lvl* *sh-hshl-abn-temp*
               *sh-nfc-sys-state* *sh-nfc-mf-state* *sh-ldn-state* *sh-ldn-proto*
               *sh-ldn-opmode* *sh-nifm-net-type* *sh-nifm-emu-prof* *sh-nifm-emu-def*
               *sh-ssl-timeout* *sh-ssl-sysobj-opt*)
         (type (unsigned-byte 64) *sh-notif-pres0* *sh-notif-pres1* *sh-pm-pid*
               *sh-hshl-clk-rate* *sh-ssl-core-mask* *sh-sock-core-mask*))

(defparameter *sh-lbl-vr-on* 0)
(defparameter *sh-nsd-chg-disabled* 0)
(defparameter *sh-nsd-env-type* 1)
(defparameter *sh-irs-active* 0)
(defparameter *sh-irs-proc-run* 0)
(defparameter *sh-pm-maint* 0)
(defparameter *sh-pow-alert-en* 0)
(defparameter *sh-pow-hiz* 0)
(defparameter *sh-pow-wd-en* 0)
(defparameter *sh-hshl-bridge-pwr* 0)
(defparameter *sh-nfc-sys-en* 1)
(defparameter *sh-nifm-sleep* 0)
(defparameter *sh-nifm-req-prio* 0)
(defparameter *sh-lr-enabled* 1)

(defparameter *sh-notif-alarm-id* 0)
(defparameter *sh-ldn-chan* 6)
(defparameter *sh-ldn-txpwr* 0)
(defparameter *sh-anif-mru* 1500)
(defparameter *sh-anif-mtu* 1500)

(defparameter *sh-lbl-als* 0)
(defparameter *sh-lbl-delay0* 0)
(defparameter *sh-lbl-delay1* 0)
(defparameter *sh-lbl-map0* 0)
(defparameter *sh-lbl-map1* 0)
(defparameter *sh-lbl-map2* 0)
(defparameter *sh-lbl-amap0* 0)
(defparameter *sh-lbl-amap1* 0)
(defparameter *sh-lbl-amap2* 0)
(defparameter *sh-lbl-vr-bright* #x3F000000)
(defparameter *sh-irs-func* 0)
(defparameter *sh-pow-alert-st* 0)
(defparameter *sh-pow-chg-type* 0)
(defparameter *sh-pow-chg-cur* 2000)
(defparameter *sh-pow-chg-volt* 4208)
(defparameter *sh-pow-vbat* 4100)
(defparameter *sh-hshl-pct* 100)
(defparameter *sh-hshl-raw-pct* 100000)
(defparameter *sh-hshl-chg-type* 1)
(defparameter *sh-hshl-volt-lvl* 4100)
(defparameter *sh-hshl-abn-temp* 0)
(defparameter *sh-nfc-sys-state* 0)
(defparameter *sh-nfc-mf-state* 0)
(defparameter *sh-ldn-state* 0)
(defparameter *sh-ldn-proto* 0)
(defparameter *sh-ldn-opmode* 0)
(defparameter *sh-nifm-net-type* 0)
(defparameter *sh-nifm-emu-prof* 0)
(defparameter *sh-nifm-emu-def* 0)
(defparameter *sh-ssl-timeout* 0)
(defparameter *sh-ssl-sysobj-opt* 1)

(defparameter *sh-notif-pres0* 0)
(defparameter *sh-notif-pres1* 0)
(defparameter *sh-pm-pid* 1)
(defparameter *sh-hshl-clk-rate* 0)
(defparameter *sh-ssl-core-mask* 0)
(defparameter *sh-sock-core-mask* 0)

(defun sysbatch-h-reset ()
  "reset Batch H system service state at boot (services-reset, hooks.lisp)"
  (setq *sh-lbl-vr-on* 0 *sh-nsd-chg-disabled* 0 *sh-nsd-env-type* 1
        *sh-irs-active* 0 *sh-irs-proc-run* 0 *sh-pm-maint* 0
        *sh-pow-alert-en* 0 *sh-pow-hiz* 0 *sh-pow-wd-en* 0
        *sh-hshl-bridge-pwr* 0 *sh-nfc-sys-en* 1 *sh-nifm-sleep* 0
        *sh-nifm-req-prio* 0 *sh-lr-enabled* 1
        *sh-notif-alarm-id* 0 *sh-ldn-chan* 6 *sh-ldn-txpwr* 0
        *sh-anif-mru* 1500 *sh-anif-mtu* 1500
        *sh-lbl-als* 0 *sh-lbl-delay0* 0 *sh-lbl-delay1* 0
        *sh-lbl-map0* 0 *sh-lbl-map1* 0 *sh-lbl-map2* 0
        *sh-lbl-amap0* 0 *sh-lbl-amap1* 0 *sh-lbl-amap2* 0
        *sh-lbl-vr-bright* #x3F000000 *sh-irs-func* 0
        *sh-pow-alert-st* 0 *sh-pow-chg-type* 0 *sh-pow-chg-cur* 2000
        *sh-pow-chg-volt* 4208 *sh-pow-vbat* 4100 *sh-hshl-pct* 100
        *sh-hshl-raw-pct* 100000 *sh-hshl-chg-type* 1 *sh-hshl-volt-lvl* 4100
        *sh-hshl-abn-temp* 0 *sh-nfc-sys-state* 0 *sh-nfc-mf-state* 0
        *sh-ldn-state* 0 *sh-ldn-proto* 0 *sh-ldn-opmode* 0
        *sh-nifm-net-type* 0 *sh-nifm-emu-prof* 0 *sh-nifm-emu-def* 0
        *sh-ssl-timeout* 0 *sh-ssl-sysobj-opt* 1
        *sh-notif-pres0* 0 *sh-notif-pres1* 0 *sh-pm-pid* 1
        *sh-hshl-clk-rate* 0 *sh-ssl-core-mask* 0 *sh-sock-core-mask* 0)
  nil)

(defmacro sysh-zero-out (var size)
  "zero SIZE bytes of output raw message VAR at macroexpand time via OUT-PUT"
  (let ((forms nil) (off 0) (rem size))
    (loop while (>= rem 8) do (push `(out-put (+ ,var ,off) 8 0) forms) (incf off 8) (decf rem 8))
    (loop while (>= rem 4) do (push `(out-put (+ ,var ,off) 4 0) forms) (incf off 4) (decf rem 4))
    (loop while (>= rem 2) do (push `(out-put (+ ,var ,off) 2 0) forms) (incf off 2) (decf rem 2))
    (when (= rem 1) (push `(out-put (+ ,var ,off) 1 0) forms))
    `(progn ,@(nreverse forms))))

(defmacro sysh-move-stub (var)
  "allocate a moved session handle for xspe::stub::IObject into VAR"
  (let ((o (gensym "OBJ")))
    `(let ((,o (obj-new (iface-of "xspe::stub::IObject") 0)))
       (declare (type (unsigned-byte 32) ,o))
       (if (= ,o obj-max)
           rc-out-of-handles
           (progn (setq ,var (session-new ,o))
                  (if (= ,var 0) rc-out-of-handles rc-ok))))))

(defmacro sysh-event-and-obj (ev-var sig obj-var iface)
  "allocate event EV-VAR (signaled SIG) and child object OBJ-VAR of IFACE"
  (let ((rc (gensym "RC")))
    `(let ((,rc (sysmisc-event ,ev-var ,sig)))
       (declare (type (unsigned-byte 32) ,rc))
       (if (= ,rc rc-ok)
           (sysmisc-give ,obj-var ,iface)
           ,rc))))

(defmacro sysh-events (&rest vars)
  "allocate an unsignaled event into each handle variable in VARS"
  (let ((rc (gensym "RC")) (form 'rc-ok))
    (dolist (v (reverse vars))
      (setq form `(let ((,rc (sysmisc-event ,v 0)))
                    (declare (type (unsigned-byte 32) ,rc))
                    (if (= ,rc rc-ok) ,form ,rc))))
    form))

;;; ---- new IPC interfaces promoted from stubs -----------------------------------------------------

(defipc-interface "nn::anif::detail::ISfAssignedNetworkInterfaceService" :prefix "anif-asgn" :fallback "stub_ok")
(defipc-interface "nn::anif::detail::ISfDriverService" :prefix "anif-drv" :fallback "stub_ok")
(defipc-interface "nn::anif::detail::ISfDriverServiceCreator" :prefix "anif-drvc" :services ("eth:nd" "wlan:nd") :fallback "stub_ok")
(defipc-interface "nn::anif::detail::ISfNetworkInterfaceService" :prefix "anif-netif" :fallback "stub_ok")
(defipc-interface "nn::anif::detail::ISfUserService" :prefix "anif-usr" :fallback "stub_ok")
(defipc-interface "nn::anif::detail::ISfUserServiceCreator" :prefix "anif-usrc" :services ("bsd:nu") :fallback "stub_ok")
(defipc-interface "nn::hshl::IBridgeSession" :prefix "hshl-br" :fallback "stub_ok")
(defipc-interface "nn::hshl::IChargeSession" :prefix "hshl-chg" :fallback "stub_ok")
(defipc-interface "nn::hshl::IChargeSetterSession" :prefix "hshl-chgs" :fallback "stub_ok")
(defipc-interface "nn::hshl::IClockSession" :prefix "hshl-clk" :fallback "stub_ok")
(defipc-interface "nn::hshl::IManager" :prefix "hshl-mgr" :services ("hshl:sys") :fallback "stub_ok")
(defipc-interface "nn::hshl::ISetterManager" :prefix "hshl-smgr" :services ("hshl:set") :fallback "stub_ok")
(defipc-interface "nn::hshl::IThermalSession" :prefix "hshl-thm" :fallback "stub_ok")
(defipc-interface "nn::hshl::IThermalSetterSession" :prefix "hshl-thms" :fallback "stub_ok")
(defipc-interface "nn::hshl::IVsysVoltageSession" :prefix "hshl-vsys" :fallback "stub_ok")
(defipc-interface "nn::ldn::detail::ISystemLocalCommunicationService" :prefix "ldn-syssvc" :fallback "stub_ok")
(defipc-interface "nn::mii::detail::IImageDatabaseService" :prefix "mii-imgdb" :fallback "stub_ok")
(defipc-interface "nn::nfc::am::detail::IAm" :prefix "nfc-am" :fallback "stub_ok")
(defipc-interface "nn::nfc::am::detail::IAmManager" :prefix "nfc-amm" :fallback "stub_ok")
(defipc-interface "nn::nfc::detail::ISystem" :prefix "nfc-sys" :fallback "stub_ok")
(defipc-interface "nn::nfc::detail::ISystemManager" :prefix "nfc-sysm" :services ("nfc:sys") :fallback "stub_ok")
(defipc-interface "nn::nfc::mifare::detail::IUser" :prefix "nfc-mfu" :fallback "stub_ok")
(defipc-interface "nn::nfc::mifare::detail::IUserManager" :prefix "nfc-mfm" :services ("nfc:mf:u") :fallback "stub_ok")
(defipc-interface "nn::nifm::detail::INetworkProfile" :prefix "nifm-prof" :fallback "stub_ok")
(defipc-interface "nn::ns::detail::ISystemUpdateControl" :prefix "ns-suc" :fallback "stub_ok")
(defipc-interface "nn::ns::detail::ISystemUpdateInterface" :prefix "ns-sui" :fallback "stub_ok")
(defipc-interface "nn::pcie::detail::ILoggedStateManager" :prefix "pcie-log" :services ("pcie:log") :fallback "stub_ok")
(defipc-interface "nn::pcie::detail::IManager" :prefix "pcie-mgr" :fallback "stub_ok")
(defipc-interface "nn::pcie::detail::ISession" :prefix "pcie-ses" :fallback "stub_ok")
(defipc-interface "nn::powctl::IPowctlManager" :prefix "powctl-mgr" :fallback "stub_ok")
(defipc-interface "nn::powctl::IPowctlSession" :prefix "powctl-ses" :fallback "stub_ok")
(defipc-interface "nn::sf::hipc::detail::IHipcManager" :prefix "hipc-mgr" :fallback "stub_ok")
(defipc-interface "nn::sprofile::srv::IBgAgentContoller" :prefix "sprof-bga" :fallback "stub_ok")
(defipc-interface "nn::sprofile::srv::IProfileControllerForDebug" :prefix "sprof-dbg" :fallback "stub_ok")
(defipc-interface "nn::sprofile::srv::IProfileImporter" :prefix "sprof-imp" :fallback "stub_ok")
(defipc-interface "nn::sprofile::srv::IProfileReader" :prefix "sprof-rdr" :fallback "stub_ok")
(defipc-interface "nn::sprofile::srv::IProfileUpdateObserver" :prefix "sprof-obs" :fallback "stub_ok")
(defipc-interface "nn::sprofile::srv::ISProfileBgAgentForSystemProcess" :prefix "sprof-bgsp" :services ("spbg:sp") :fallback "stub_ok")
(defipc-interface "nn::sprofile::srv::ISprofileServiceForBgAgent" :prefix "sprof-bg" :fallback "stub_ok")
(defipc-interface "nn::sprofile::srv::ISprofileServiceForSystemProcess" :prefix "sprof-sys" :fallback "stub_ok")
(defipc-interface "nn::ssl::sf::ISslContextForSystem" :prefix "ssl-ctxs" :fallback "stub_ok")

;;; ---- aocsrv (3 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 300 "SetupHostAddOnContent"
  :args ((pid pid))
  rc-ok)

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 301 "GetRegisteredAddOnContentPath"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::aocsrv::detail::IAddOnContentManager" 302 "UpdateCachedList"
  rc-ok)


;;; ---- sf (5 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::sf::hipc::detail::IHipcManager" 0 "ConvertCurrentObjectToDomain"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 1) rc-ok)

(defipc-command "nn::sf::hipc::detail::IHipcManager" 1 "CopyFromCurrentDomain"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 move))
  (sysh-move-stub out-handle0))

(defipc-command "nn::sf::hipc::detail::IHipcManager" 2 "CloneCurrentObject"
  :out-handles ((out-handle0 move))
  (sysh-move-stub out-handle0))

(defipc-command "nn::sf::hipc::detail::IHipcManager" 3 "QueryPointerBufferSize"
  :outs ((out-raw (bytes #x2 2)))
  (out-put out-raw 2 #x1000) rc-ok)

(defipc-command "nn::sf::hipc::detail::IHipcManager" 4 "CloneCurrentObjectEx"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 move))
  (sysh-move-stub out-handle0))


;;; ---- lbl (21 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::lbl::detail::ILblController" 0 "SaveCurrentSetting"
  rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 1 "LoadCurrentSetting"
  rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 9 "EnableDimming"
  (setq *lbl-dimming* 1) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 10 "DisableDimming"
  (setq *lbl-dimming* 0) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 12 "EnableAutoBrightnessControl"
  (setq *lbl-auto* 1) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 13 "DisableAutoBrightnessControl"
  (setq *lbl-auto* 0) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 15 "SetAmbientLightSensorValue"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-lbl-als* (wr32 in-raw)) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 16 "GetAmbientLightSensorValue"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 4 *sh-lbl-als*) (out-put (+ out-raw 4) 4 0) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 17 "SetBrightnessReflectionDelayLevel"
  :args ((in-raw (bytes #x8 8)))
  (setq *sh-lbl-delay0* (wr32 in-raw) *sh-lbl-delay1* (wr32 (+ in-raw 4))) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 18 "GetBrightnessReflectionDelayLevel"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-lbl-delay0*) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 19 "SetCurrentBrightnessMapping"
  :args ((in-raw (bytes #xC 4)))
  (setq *sh-lbl-map0* (wr32 in-raw) *sh-lbl-map1* (wr32 (+ in-raw 4)) *sh-lbl-map2* (wr32 (+ in-raw 8))) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 20 "GetCurrentBrightnessMapping"
  :outs ((out-raw (bytes #xC 4)))
  (out-put out-raw 4 *sh-lbl-map0*) (out-put (+ out-raw 4) 4 *sh-lbl-map1*) (out-put (+ out-raw 8) 4 *sh-lbl-map2*) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 21 "SetCurrentAmbientLightSensorMapping"
  :args ((in-raw (bytes #xC 4)))
  (setq *sh-lbl-amap0* (wr32 in-raw) *sh-lbl-amap1* (wr32 (+ in-raw 4)) *sh-lbl-amap2* (wr32 (+ in-raw 8))) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 22 "GetCurrentAmbientLightSensorMapping"
  :outs ((out-raw (bytes #xC 4)))
  (out-put out-raw 4 *sh-lbl-amap0*) (out-put (+ out-raw 4) 4 *sh-lbl-amap1*) (out-put (+ out-raw 8) 4 *sh-lbl-amap2*) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 23 "IsAmbientLightSensorAvailable"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 24 "SetCurrentBrightnessSettingForVrMode"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-lbl-vr-bright* (wr32 in-raw)) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 25 "GetCurrentBrightnessSettingForVrMode"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-lbl-vr-bright*) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 26 "EnableVrMode"
  (setq *sh-lbl-vr-on* 1) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 27 "DisableVrMode"
  (setq *sh-lbl-vr-on* 0) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 28 "IsVrModeEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sh-lbl-vr-on*) rc-ok)

(defipc-command "nn::lbl::detail::ILblController" 29 "IsAutoBrightnessControlSupported"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)


;;; ---- nsd (22 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::nsd::detail::IManager" 5 "GetSettingUrl"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 10 "GetSettingName"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 12 "GetDeviceId"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 13 "DeleteSettings"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::nsd::detail::IManager" 14 "ImportSettings"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5) (buf1 #x6))
  (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 15 "SetChangeEnvironmentIdentifierDisabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *sh-nsd-chg-disabled* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 30 "GetNasServiceSetting"
  :buffers ((buf0 #x16) (buf1 #x15))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 31 "GetNasServiceSettingEx"
  :buffers ((buf0 #x16) (buf1 #x15))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 40 "GetNasRequestFqdn"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 41 "GetNasRequestFqdnEx"
  :buffers ((buf0 #x16))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 42 "GetNasApiFqdn"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 43 "GetNasApiFqdnEx"
  :buffers ((buf0 #x16))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 50 "GetCurrentSetting"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 51 "WriteTestParameter"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nsd::detail::IManager" 52 "ReadTestParameter"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 60 "ReadSaveDataFromFsForTest"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 61 "WriteSaveDataToFsForTest"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nsd::detail::IManager" 62 "DeleteSaveDataOfFsForTest"
  rc-ok)

(defipc-command "nn::nsd::detail::IManager" 63 "IsChangeEnvironmentIdentifierDisabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sh-nsd-chg-disabled*) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 64 "SetWithoutDomainExchangeFqdns"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nsd::detail::IManager" 101 "SetApplicationServerEnvironmentType"
  :args ((in-raw (bytes #x1 1)))
  (setq *sh-nsd-env-type* (wr8 in-raw)) rc-ok)

(defipc-command "nn::nsd::detail::IManager" 102 "DeleteApplicationServerEnvironmentType"
  (setq *sh-nsd-env-type* 1) rc-ok)


;;; ---- irsensor (15 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::irsensor::IIrSensorServer" 302 "ActivateIrsensor"
  :args ((pid pid))
  (setq *sh-irs-active* 1) rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 305 "StopImageProcessor"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  (setq *sh-irs-proc-run* 0) rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 306 "RunMomentProcessor"
  :args ((pid pid) (in-raw (bytes #x28 8)))
  (setq *sh-irs-proc-run* 1) rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 307 "RunClusteringProcessor"
  :args ((pid pid) (in-raw (bytes #x30 8)))
  (setq *sh-irs-proc-run* 2) rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 308 "RunImageTransferProcessor"
  :args ((pid pid) (in-raw (bytes #x28 8)))
  :handles ((handle0 copy))
  (setq *sh-irs-proc-run* 3) rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 309 "GetImageTransferProcessorState"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x10 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 310 "RunTeraPluginProcessor"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  (setq *sh-irs-proc-run* 4) rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 312 "RunPointingProcessor"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  (setq *sh-irs-proc-run* 5) rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 313 "SuspendImageProcessor"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  (setq *sh-irs-proc-run* 0) rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 314 "CheckFirmwareVersion"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 315 "SetFunctionLevel"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  (setq *sh-irs-func* (wr32 in-raw)) rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 316 "RunImageTransferExProcessor"
  :args ((pid pid) (in-raw (bytes #x30 8)))
  :handles ((handle0 copy))
  (setq *sh-irs-proc-run* 6) rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 317 "RunIrLedProcessor"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  (setq *sh-irs-proc-run* 7) rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 318 "StopImageProcessorAsync"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  (setq *sh-irs-proc-run* 0) rc-ok)

(defipc-command "nn::irsensor::IIrSensorServer" 319 "ActivateIrsensorWithFunctionLevel"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  (setq *sh-irs-active* 1 *sh-irs-func* (wr32 in-raw)) rc-ok)


;;; ---- notifica (16 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::notification::server::INotificationServices" 500 "RegisterAlarmSetting"
  :buffers ((buf0 #x15) (buf1 #x5))
  :outs ((out-raw (bytes #x2 2)))
  (setq *sh-notif-alarm-id* (wrap 16 (+ *sh-notif-alarm-id* 1))) (out-put out-raw 2 *sh-notif-alarm-id*) rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 510 "UpdateAlarmSetting"
  :buffers ((buf0 #x15) (buf1 #x5))
  rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 530 "LoadApplicationParameter"
  :args ((in-raw (bytes #x2 2)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 540 "DeleteAlarmSetting"
  :args ((in-raw (bytes #x2 2)))
  rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 1020 "DeleteNotification"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 1500 "SetNotificationPresentationSetting"
  :args ((in-raw (bytes #x11 1)))
  (setq *sh-notif-pres0* (wr64 (+ in-raw 1)) *sh-notif-pres1* (wr64 (+ in-raw 9))) rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 1510 "GetNotificationPresentationSetting"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 8 *sh-notif-pres0*) (out-put (+ out-raw 8) 8 *sh-notif-pres1*) rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 2000 "GetAlarmSetting"
  :args ((in-raw (bytes #x2 2)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 2001 "GetAlarmSettingWithApplicationParameter"
  :args ((in-raw (bytes #x2 2)))
  :buffers ((buf0 #x16) (buf1 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 2010 "SetAlarmSettingIsMuted"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 2020 "IsAlarmSettingDeletable"
  :args ((in-raw (bytes #x2 2)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 3000 "Cmd3000"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 3010 "Cmd3010"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 8000 "RegisterAppletResourceUserId"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 8010 "UnregisterAppletResourceUserId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::notification::server::INotificationServices" 9000 "GetAlarmSettingNextNotificationTime"
  :args ((in-raw (bytes #x2 2)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)


;;; ---- pm (23 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::pm::detail::IBootModeInterface" 1 "SetMaintenanceBoot"
  (setq *sh-pm-maint* 1) rc-ok)

(defipc-command "nn::pm::detail::IBootModeInterface" 2 "Cmd2"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pm::detail::IBootModeInterface" 3 "Cmd3"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::pm::detail::IDebugMonitorInterface" 0 "GetJitDebugProcessIdList"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pm::detail::IDebugMonitorInterface" 1 "StartProcess"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::pm::detail::IDebugMonitorInterface" 2 "GetProcessId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sh-pm-pid*) rc-ok)

(defipc-command "nn::pm::detail::IDebugMonitorInterface" 3 "HookToCreateProcess"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::pm::detail::IDebugMonitorInterface" 4 "GetApplicationProcessId"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sh-pm-pid*) rc-ok)

(defipc-command "nn::pm::detail::IDebugMonitorInterface" 5 "HookToCreateApplicationProcess"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::pm::detail::IInformationInterface" 1 "GetAppletCurrentResourceLimitValues"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::pm::detail::IInformationInterface" 2 "GetAppletPeakResourceLimitValues"
  :outs ((out-raw (bytes #x18 8)))
  (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::pm::detail::IShellInterface" 0 "LaunchProgram"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x8 8)))
  (setq *sh-pm-pid* (+ *sh-pm-pid* 1)) (out-put out-raw 8 *sh-pm-pid*) rc-ok)

(defipc-command "nn::pm::detail::IShellInterface" 1 "TerminateProcess"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::pm::detail::IShellInterface" 2 "TerminateProgram"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::pm::detail::IShellInterface" 3 "GetProcessEventHandle"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::pm::detail::IShellInterface" 4 "GetProcessEventInfo"
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 8 *sh-pm-pid*) (out-put (+ out-raw 8) 8 0) rc-ok)

(defipc-command "nn::pm::detail::IShellInterface" 5 "NotifyBootFinished"
  rc-ok)

(defipc-command "nn::pm::detail::IShellInterface" 6 "GetApplicationProcessIdForShell"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sh-pm-pid*) rc-ok)

(defipc-command "nn::pm::detail::IShellInterface" 7 "BoostSystemMemoryResourceLimit"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::pm::detail::IShellInterface" 8 "BoostApplicationThreadResourceLimit"
  rc-ok)

(defipc-command "nn::pm::detail::IShellInterface" 9 "GetBootFinishedEventHandle"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 1))

(defipc-command "nn::pm::detail::IShellInterface" 10 "BoostSystemThreadResourceLimit"
  rc-ok)

(defipc-command "nn::pm::detail::IShellInterface" 12 "GetProcessId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sh-pm-pid*) rc-ok)


;;; ---- powctl (58 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::powctl::IPowctlManager" 0 "OpenSession_3"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::powctl::IPowctlSession"))
  (sysmisc-give out-obj0 "nn::powctl::IPowctlSession"))

(defipc-command "nn::powctl::IPowctlSession" 0 "GetAlertEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::powctl::IPowctlSession" 1 "SetAlertEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *sh-pow-alert-en* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 2 "GetAlertStatus"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-pow-alert-st*) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 3 "ClearAlertStatus"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-pow-alert-st* (logand *sh-pow-alert-st* (lognot (wr32 in-raw)))) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 4 "Cmd4"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 5 "Cmd5"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 6 "Cmd6"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 7 "Cmd7"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 8 "Cmd8"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 9 "Cmd9"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 10 "Cmd10"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 11 "GetChargeType"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-pow-chg-type*) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 12 "SetChargeType"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-pow-chg-type* (wr32 in-raw)) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 13 "SetChargeCurrentLimitInMilliAmpere"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-pow-chg-cur* (wr32 in-raw)) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 14 "GetChargeVoltageLimitInMilliVolt"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-pow-chg-volt*) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 15 "SetChargeVoltageLimitInMilliVolt"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-pow-chg-volt* (wr32 in-raw)) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 16 "SetChargeConfig"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 17 "GetHiZ"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sh-pow-hiz*) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 18 "SetHiZ"
  :args ((in-raw (bytes #x1 1)))
  (setq *sh-pow-hiz* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 19 "GetAverageChargeCurrentInMilliAmpere"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 1500) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 20 "GetChargeCurrentInMilliAmpere"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 1500) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 21 "Cmd21"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 22 "Cmd22"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 23 "Cmd23"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 24 "Cmd24"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 25 "GetParameter"
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 26 "SetParameter"
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 27 "Cmd27"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 28 "Cmd28"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 29 "Cmd29"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 30 "Cmd30"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 31 "Cmd31"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 32 "Cmd32"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 33 "Cmd33"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 34 "Cmd34"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 35 "Cmd35"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 36 "Cmd36"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 37 "Cmd37"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 38 "Cmd38"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 39 "Cmd39"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 40 "GetAverageBatteryVoltageInMilliVolt"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-pow-vbat*) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 41 "SetBatteryVoltageAlertMinInMilliVolt"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 42 "SetBatteryVoltageAlertMaxInMilliVolt"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 43 "GetWatchdogTimerEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sh-pow-wd-en*) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 44 "SetWatchdogTimerEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *sh-pow-wd-en* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 45 "SetWatchdogTimerPeriod"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 46 "ResetWatchdogTimer"
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 47 "Cmd47"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 48 "Cmd48"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 49 "GetBatteryVoltageInMilliVolt"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-pow-vbat*) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 50 "GetAverageVoltageTimeConstant"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 51 "GetChargeCurrentLimitInMilliAmpere"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-pow-chg-cur*) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 52 "Cmd52"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 53 "Cmd53"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 54 "GetVfOcvInMilliVolt"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-pow-vbat*) rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 55 "Cmd55"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::powctl::IPowctlSession" 56 "Cmd56"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)


;;; ---- hshl (38 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::hshl::IBridgeSession" 0 "GetStateChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::hshl::IChargeSession" 0 "GetStateChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::hshl::IChargeSession" 1 "SetStateChangeSet"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hshl::IChargeSetterSession" 0 "SetBatteryPercentage"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-hshl-pct* (wr32 in-raw)) rc-ok)

(defipc-command "nn::hshl::IChargeSetterSession" 1 "SetRawBatteryPercentage"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-hshl-raw-pct* (wr32 in-raw)) rc-ok)

(defipc-command "nn::hshl::IChargeSetterSession" 2 "SetChargerType"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-hshl-chg-type* (wr32 in-raw)) rc-ok)

(defipc-command "nn::hshl::IChargeSetterSession" 3 "SetBatteryVoltageLevel"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-hshl-volt-lvl* (wr32 in-raw)) rc-ok)

(defipc-command "nn::hshl::IChargeSetterSession" 4 "Cmd4"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::hshl::IChargeSetterSession" 5 "Cmd5"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::hshl::IChargeSetterSession" 6 "Cmd6"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hshl::IChargeSetterSession" 7 "Cmd7"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hshl::IClockSession" 0 "GetStateChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::hshl::IManager" 0 "GetBatteryPercentage"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-hshl-pct*) rc-ok)

(defipc-command "nn::hshl::IManager" 1 "GetChargerType"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-hshl-chg-type*) rc-ok)

(defipc-command "nn::hshl::IManager" 2 "OpenChargeSession"
  :out-objects ((out-obj0 "nn::hshl::IChargeSession"))
  (sysmisc-give out-obj0 "nn::hshl::IChargeSession"))

(defipc-command "nn::hshl::IManager" 3 "GetRawBatteryPercentage"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-hshl-raw-pct*) rc-ok)

(defipc-command "nn::hshl::IManager" 4 "GetBatteryVoltageLevel"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-hshl-volt-lvl*) rc-ok)

(defipc-command "nn::hshl::IManager" 5 "OpenThermalSession"
  :out-objects ((out-obj0 "nn::hshl::IThermalSession"))
  (sysmisc-give out-obj0 "nn::hshl::IThermalSession"))

(defipc-command "nn::hshl::IManager" 6 "GetAbnormalTemperatureSet"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-hshl-abn-temp*) rc-ok)

(defipc-command "nn::hshl::IManager" 7 "OpenClockSession"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::hshl::IClockSession"))
  (sysmisc-give out-obj0 "nn::hshl::IClockSession"))

(defipc-command "nn::hshl::IManager" 8 "GetClockRate"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sh-hshl-clk-rate*) rc-ok)

(defipc-command "nn::hshl::IManager" 9 "OpenBridgeSession"
  :out-objects ((out-obj0 "nn::hshl::IBridgeSession"))
  (sysmisc-give out-obj0 "nn::hshl::IBridgeSession"))

(defipc-command "nn::hshl::IManager" 10 "GetBridgePowerSupply"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sh-hshl-bridge-pwr*) rc-ok)

(defipc-command "nn::hshl::IManager" 11 "OpenVsysVoltageSession"
  :out-objects ((out-obj0 "nn::hshl::IVsysVoltageSession"))
  (sysmisc-give out-obj0 "nn::hshl::IVsysVoltageSession"))

(defipc-command "nn::hshl::IManager" 12 "GetIsBatteryEnoughForFullAwake"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::hshl::IManager" 13 "GetIsCharging"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::hshl::IManager" 14 "Cmd14"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hshl::IManager" 15 "Cmd15"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::hshl::ISetterManager" 0 "OpenChargeSession_2"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::hshl::IChargeSetterSession"))
  (sysmisc-give out-obj0 "nn::hshl::IChargeSetterSession"))

(defipc-command "nn::hshl::ISetterManager" 1 "OpenThermalSession_2"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::hshl::IThermalSetterSession"))
  (sysmisc-give out-obj0 "nn::hshl::IThermalSetterSession"))

(defipc-command "nn::hshl::ISetterManager" 2 "SetClockRate"
  :args ((in-raw (bytes #x10 8)))
  (setq *sh-hshl-clk-rate* (wr64 (+ in-raw 8))) rc-ok)

(defipc-command "nn::hshl::ISetterManager" 3 "SetBridgePowerSupply"
  :args ((in-raw (bytes #x1 1)))
  (setq *sh-hshl-bridge-pwr* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::hshl::ISetterManager" 4 "Cmd4"
  rc-ok)

(defipc-command "nn::hshl::ISetterManager" 5 "Cmd5"
  rc-ok)

(defipc-command "nn::hshl::IThermalSession" 0 "GetAbnormalTemperatureEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::hshl::IThermalSession" 1 "SetAbnormalTemperatureEventMask"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hshl::IThermalSetterSession" 0 "SetAbnormalTemperatureSet"
  :args ((in-raw (bytes #x8 8)))
  (setq *sh-hshl-abn-temp* (wr32 (+ in-raw 4))) rc-ok)

(defipc-command "nn::hshl::IVsysVoltageSession" 0 "GetStateChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))


;;; ---- nfc (50 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::nfc::am::detail::IAm" 0 "Initialize"
  rc-ok)

(defipc-command "nn::nfc::am::detail::IAm" 1 "Finalize"
  rc-ok)

(defipc-command "nn::nfc::am::detail::IAm" 2 "NotifyForegroundApplet"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfc::am::detail::IAmManager" 0 "CreateAmInterface"
  :out-objects ((out-obj0 "nn::nfc::am::detail::IAm"))
  (sysmisc-give out-obj0 "nn::nfc::am::detail::IAm"))

(defipc-command "nn::nfc::detail::ISystem" 0 "Initialize"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  (setq *sh-nfc-sys-state* 1) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 1 "Finalize"
  (setq *sh-nfc-sys-state* 0) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 2 "GetStateOld"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-nfc-sys-state*) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 3 "IsNfcEnabledOld"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sh-nfc-sys-en*) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 100 "SetNfcEnabledOld"
  :args ((in-raw (bytes #x1 1)))
  (setq *sh-nfc-sys-en* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 400 "Initialize_400"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  (setq *sh-nfc-sys-state* 1) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 401 "Finalize_401"
  (setq *sh-nfc-sys-state* 0) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 402 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-nfc-sys-state*) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 403 "IsNfcEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sh-nfc-sys-en*) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 404 "ListDevices"
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 405 "GetDeviceState"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 406 "GetNpadId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 407 "AttachAvailabilityChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::nfc::detail::ISystem" 408 "StartDetection"
  :args ((in-raw (bytes #xC 4)))
  rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 409 "StopDetection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 410 "GetTagInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 411 "AttachActivateEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::nfc::detail::ISystem" 412 "AttachDeactivateEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::nfc::detail::ISystem" 500 "SetNfcEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *sh-nfc-sys-en* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 510 "OutputTestWave"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 1000 "ReadMifare"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 1001 "WriteMifare"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 1300 "SendCommandByPassThrough"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 1301 "KeepPassThroughSession"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfc::detail::ISystem" 1302 "ReleasePassThroughSession"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfc::detail::ISystemManager" 0 "CreateSystemInterface"
  :out-objects ((out-obj0 "nn::nfc::detail::ISystem"))
  (sysmisc-give out-obj0 "nn::nfc::detail::ISystem"))

(defipc-command "nn::nfc::detail::IUser" 1000 "ReadMifare"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfc::detail::IUser" 1001 "WriteMifare"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nfc::detail::IUser" 1300 "SendCommandByPassThrough"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfc::detail::IUser" 1301 "KeepPassThroughSession"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfc::detail::IUser" 1302 "ReleasePassThroughSession"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfc::mifare::detail::IUser" 0 "Initialize"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  (setq *sh-nfc-mf-state* 1) rc-ok)

(defipc-command "nn::nfc::mifare::detail::IUser" 1 "Finalize"
  (setq *sh-nfc-mf-state* 0) rc-ok)

(defipc-command "nn::nfc::mifare::detail::IUser" 2 "ListDevices"
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfc::mifare::detail::IUser" 3 "StartDetection_2"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfc::mifare::detail::IUser" 4 "StopDetection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nfc::mifare::detail::IUser" 5 "ReadMifare"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfc::mifare::detail::IUser" 6 "WriteMifare"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::nfc::mifare::detail::IUser" 7 "GetTagInfo"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nfc::mifare::detail::IUser" 8 "AttachActivateEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::nfc::mifare::detail::IUser" 9 "AttachDeactivateEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::nfc::mifare::detail::IUser" 10 "GetState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-nfc-mf-state*) rc-ok)

(defipc-command "nn::nfc::mifare::detail::IUser" 11 "GetDeviceState"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfc::mifare::detail::IUser" 12 "GetNpadId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nfc::mifare::detail::IUser" 13 "AttachAvailabilityChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::nfc::mifare::detail::IUserManager" 0 "CreateUserInterface"
  :out-objects ((out-obj0 "nn::nfc::mifare::detail::IUser"))
  (sysmisc-give out-obj0 "nn::nfc::mifare::detail::IUser"))


;;; ---- ldn (53 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 0 "GetState_2"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-ldn-state*) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 1 "GetNetworkInfo_2"
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 2 "GetIpv4Address_2"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 3 "GetDisconnectReason_2"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 4 "GetSecurityParameter_2"
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 5 "GetNetworkConfig_2"
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 100 "GetStateChangeEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 101 "GetNetworkInfoAndHistory"
  :buffers ((buf0 #x1A) (buf1 #xA))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 102 "Scan"
  :args ((in-raw (bytes #x68 8)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x2 2)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 103 "ScanPrivate"
  :args ((in-raw (bytes #x68 8)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x2 2)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 104 "SetWirelessControllerPolicy"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 105 "SetWirelessAudioPolicy"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 106 "SetProtocol"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-ldn-proto* (wr32 in-raw)) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 200 "OpenAccessPoint"
  (setq *sh-ldn-state* 2) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 201 "CloseAccessPoint"
  (setq *sh-ldn-state* 1) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 202 "CreateNetwork"
  :args ((in-raw (bytes #x98 8)))
  (setq *sh-ldn-state* 3) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 203 "CreateNetworkPrivate"
  :args ((in-raw (bytes #xB8 8)))
  :buffers ((buf0 #x9))
  rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 204 "DestroyNetwork"
  (setq *sh-ldn-state* 2) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 205 "Reject"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 206 "SetAdvertiseData"
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 207 "SetStationAcceptPolicy"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 208 "AddAcceptFilterEntry"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 209 "ClearAcceptFilter"
  rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 300 "OpenStation"
  (setq *sh-ldn-state* 4) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 301 "CloseStation"
  (setq *sh-ldn-state* 1) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 302 "Connect"
  :args ((in-raw (bytes #x7C 4)))
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 303 "ConnectPrivate"
  :args ((in-raw (bytes #xC0 8)))
  rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 304 "Disconnect"
  (setq *sh-ldn-state* 4) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 400 "Initialize_2"
  :args ((pid pid))
  (setq *sh-ldn-state* 1) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 401 "Finalize_2"
  (setq *sh-ldn-state* 0) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 402 "SetOperationMode"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-ldn-opmode* (wr32 in-raw)) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 403 "InitializeWithVersion"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  (setq *sh-ldn-state* 1) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 404 "InitializeWithPriority"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  (setq *sh-ldn-state* 1) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 500 "EnableActionFrame"
  :args ((in-raw (bytes #x80 8)))
  rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 501 "DisableActionFrame"
  rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 502 "SendActionFrame"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 503 "RecvActionFrame"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x18 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 505 "SetHomeChannel"
  :args ((in-raw (bytes #x2 2)))
  (setq *sh-ldn-chan* (wr16 in-raw)) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 600 "SetTxPower"
  :args ((in-raw (bytes #x2 2)))
  (setq *sh-ldn-txpwr* (wr16 in-raw)) rc-ok)

(defipc-command "nn::ldn::detail::ISystemLocalCommunicationService" 601 "ResetTxPower"
  (setq *sh-ldn-txpwr* 0) rc-ok)

(defipc-command "nn::ldn::detail::ISystemServiceCreator" 0 "CreateSystemLocalCommunicationService"
  :out-objects ((out-obj0 "nn::ldn::detail::ISystemLocalCommunicationService"))
  (sysmisc-give out-obj0 "nn::ldn::detail::ISystemLocalCommunicationService"))

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 105 "SetWirelessAudioPolicy"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 205 "Reject"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 209 "ClearAcceptFilter"
  rc-ok)

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 303 "ConnectPrivate"
  :args ((in-raw (bytes #xC0 8)))
  rc-ok)

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 403 "SetOperationMode"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 500 "EnableActionFrame"
  :args ((in-raw (bytes #x80 8)))
  rc-ok)

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 501 "DisableActionFrame"
  rc-ok)

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 502 "SendActionFrame"
  :args ((in-raw (bytes #x14 4)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 503 "RecvActionFrame"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x18 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 24) rc-ok)

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 505 "SetHomeChannel"
  :args ((in-raw (bytes #x2 2)))
  rc-ok)

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 600 "SetTxPower"
  :args ((in-raw (bytes #x2 2)))
  rc-ok)

(defipc-command "nn::ldn::detail::IUserLocalCommunicationService" 601 "ResetTxPower"
  rc-ok)


;;; ---- lr (41 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::lr::IAddOnContentLocationResolver" 0 "ResolveAddOnContentPath"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lr::IAddOnContentLocationResolver" 1 "RegisterAddOnContentStorage"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::lr::IAddOnContentLocationResolver" 2 "UnregisterAllAddOnContentPath"
  rc-ok)

(defipc-command "nn::lr::IAddOnContentLocationResolver" 3 "RefreshApplicationAddOnContent"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::lr::IAddOnContentLocationResolver" 4 "UnregisterApplicationAddOnContent"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::lr::IAddOnContentLocationResolver" 5 "GetRegisteredAddOnContentPaths"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x16) (buf1 #x16))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::lr::IAddOnContentLocationResolver" 6 "RegisterAddOnContentPath"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::lr::IAddOnContentLocationResolver" 7 "RegisterAddOnContentPaths"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x15) (buf1 #x15))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 0 "ResolveProgramPath"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lr::ILocationResolver" 1 "RedirectProgramPath"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 2 "ResolveApplicationControlPath"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lr::ILocationResolver" 3 "ResolveApplicationHtmlDocumentPath"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lr::ILocationResolver" 4 "ResolveDataPath"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lr::ILocationResolver" 5 "RedirectApplicationControlPath"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 6 "RedirectApplicationHtmlDocumentPath"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 7 "ResolveApplicationLegalInformationPath"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lr::ILocationResolver" 8 "RedirectApplicationLegalInformationPath"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 9 "Refresh"
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 10 "RedirectApplicationProgramPath"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 11 "ClearApplicationRedirection"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 12 "EraseProgramRedirection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 13 "EraseApplicationControlRedirection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 14 "EraseApplicationHtmlDocumentRedirection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 15 "EraseApplicationLegalInformationRedirection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 16 "ResolveProgramPathForDebug"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lr::ILocationResolver" 17 "RedirectProgramPathForDebug"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 18 "RedirectApplicationProgramPathForDebug"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 19 "EraseProgramRedirectionForDebug"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::lr::ILocationResolver" 20 "Disable"
  rc-ok)

(defipc-command "nn::lr::ILocationResolverManager" 2 "RefreshLocationResolver"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::lr::ILocationResolverManager" 4 "SetEnabled"
  :buffers ((buf0 #x5))
  (when (and (/= buf0 0) (>= buf0-size 1)) (setq *sh-lr-enabled* (if (/= (wr8 buf0) 0) 1 0))) rc-ok)

(defipc-command "nn::lr::IRegisteredLocationResolver" 0 "ResolveProgramPath_2"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lr::IRegisteredLocationResolver" 1 "RegisterProgramPath"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::lr::IRegisteredLocationResolver" 2 "UnregisterProgramPath"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::lr::IRegisteredLocationResolver" 3 "RedirectProgramPath_2"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::lr::IRegisteredLocationResolver" 4 "ResolveHtmlDocumentPath"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::lr::IRegisteredLocationResolver" 5 "RegisterHtmlDocumentPath"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::lr::IRegisteredLocationResolver" 6 "UnregisterHtmlDocumentPath"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::lr::IRegisteredLocationResolver" 7 "RedirectHtmlDocumentPath"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::lr::IRegisteredLocationResolver" 8 "Refresh_2"
  rc-ok)

(defipc-command "nn::lr::IRegisteredLocationResolver" 9 "RefreshExcluding"
  :buffers ((buf0 #x5))
  rc-ok)


;;; ---- mii (33 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::mii::detail::IDatabaseService" 10 "UpdateLatest1"
  :args ((in-raw (bytes #x48 8)))
  :outs ((out-raw (bytes #x44 4)))
  (sysh-zero-out out-raw 68) rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 11 "FindIndex"
  :args ((in-raw (bytes #x11 1)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 12 "Move"
  :args ((in-raw (bytes #x14 4)))
  rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 13 "AddOrReplace"
  :args ((in-raw (bytes #x44 4)))
  rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 14 "Delete"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 15 "DestroyFile"
  rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 16 "DeleteFile"
  rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 17 "Format"
  rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 18 "Import"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 19 "Export"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 20 "IsBrokenDatabaseWithClearFlag"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0) rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 23 "Convert"
  :args ((in-raw (bytes #x60 8)))
  :outs ((out-raw (bytes #x58 8)))
  (sysh-zero-out out-raw 88) rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 24 "ConvertCoreDataToCharInfo"
  :args ((in-raw (bytes #x30 8)))
  :outs ((out-raw (bytes #x58 8)))
  (sysh-zero-out out-raw 88) rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 25 "ConvertCharInfoToCoreData"
  :args ((in-raw (bytes #x58 8)))
  :outs ((out-raw (bytes #x30 8)))
  (sysh-zero-out out-raw 48) rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 26 "Append"
  :args ((in-raw (bytes #x58 8)))
  rc-ok)

(defipc-command "nn::mii::detail::IDatabaseService" 27 "ImportMigrationData"
  :args ((in-raw (bytes #x44 4)))
  :buffers ((buf0 #x22))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 0 "Initialize"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 10 "Reload"
  rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 11 "GetCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 12 "IsEmpty"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 13 "IsFull"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0) rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 14 "GetAttribute"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x3A 2)))
  (sysh-zero-out out-raw 58) rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 15 "LoadImage"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 16 "AddOrUpdateImage"
  :args ((in-raw (bytes #x3A 2)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 17 "DeleteImages"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 18 "AddImageForMigration"
  :args ((in-raw (bytes #x3A 2)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 19 "ClearHeaderForMigration"
  rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 20 "SaveHeaderForMigration"
  rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 100 "DeleteFile"
  rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 101 "DestroyFile"
  rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 102 "ImportFile"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 103 "ExportFile"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::mii::detail::IImageDatabaseService" 104 "ForceInitialize"
  :args ((in-raw (bytes #x1 1)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)


;;; ---- nifm (62 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::nifm::detail::IGeneralService" 6 "EnumerateNetworkInterfaces"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #xA))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 7 "EnumerateNetworkProfiles"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 8 "GetNetworkProfile"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 9 "SetNetworkProfile"
  :buffers ((buf0 #x19 u8 #x301))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 10 "RemoveNetworkProfile"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 11 "GetScanDataOld"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 13 "GetCurrentAccessPointOld"
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 14 "CreateTemporaryNetworkProfile"
  :buffers ((buf0 #x19 u8 #x301))
  :outs ((out-raw (bytes #x10 8)))
  :out-objects ((out-obj0 "nn::nifm::detail::INetworkProfile"))
  (sysh-zero-out out-raw 16) (sysmisc-give out-obj0 "nn::nifm::detail::INetworkProfile"))

(defipc-command "nn::nifm::detail::IGeneralService" 23 "PutToSleep"
  (setq *sh-nifm-sleep* 1) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 24 "WakeUp"
  (setq *sh-nifm-sleep* 0) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 25 "GetSsidListVersion"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 26 "SetExclusiveClient"
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 27 "GetDefaultIpSetting"
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 28 "SetDefaultIpSetting"
  :buffers ((buf0 #x19 u8 #x301))
  rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 29 "SetWirelessCommunicationEnabledForTest"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 30 "SetEthernetCommunicationEnabledForTest"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 31 "GetTelemetorySystemEventReadableHandle"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::nifm::detail::IGeneralService" 32 "GetTelemetryInfo"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 35 "GetScanData"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 36 "GetCurrentAccessPoint"
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 37 "Shutdown"
  rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 38 "GetAllowedChannels"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 39 "NotifyApplicationSuspended"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 40 "SetAcceptableNetworkTypeFlag"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-nifm-net-type* (wr32 in-raw)) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 41 "GetAcceptableNetworkTypeFlag"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-nifm-net-type*) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 42 "NotifyConnectionStateChanged"
  rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 43 "SetWowlDelayedWakeTime"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 44 "IsWiredConnectionAvailable"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 (if (nifm-online-p) 1 0)) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 45 "IsNetworkEmulationFeatureEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 46 "SelectActiveNetworkEmulationProfileIdForDebug"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-nifm-emu-prof* (wr32 in-raw)) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 47 "GetScanData_47"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 48 "ResetActiveNetworkEmulationProfileId"
  (setq *sh-nifm-emu-prof* 0) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 49 "GetActiveNetworkEmulationProfileId"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-nifm-emu-prof*) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 50 "IsRewriteFeatureEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 51 "CreateRewriteRule"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x15))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 52 "DestroyRewriteRule"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 53 "IsActiveNetworkEmulationProfileIdSelected"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 (if (/= *sh-nifm-emu-prof* 0) 1 0)) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 54 "SelectDefaultNetworkEmulationProfileId"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-nifm-emu-def* (wr32 in-raw)) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 55 "GetDefaultNetworkEmulationProfileId"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-nifm-emu-def*) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 56 "GetNetworkEmulationProfile"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x32))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nifm::detail::IGeneralService" 57 "SetWowlTcpKeepAliveTimeout"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::nifm::detail::INetworkProfile" 0 "Update"
  :buffers ((buf0 #x19 u8 #x301))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::nifm::detail::INetworkProfile" 1 "PersistOld"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::nifm::detail::INetworkProfile" 2 "Persist"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 8 "SetPriority"
  :args ((in-raw (bytes #x1 1)))
  (setq *sh-nifm-req-prio* (wr8 in-raw)) rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 9 "SetNetworkProfileId"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 10 "SetRejectable"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 12 "SetPersistent"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 13 "SetInstant"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 14 "SetSustainable"
  :args ((in-raw (bytes #x2 2)))
  rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 15 "SetRawPriority"
  :args ((in-raw (bytes #x1 1)))
  (setq *sh-nifm-req-prio* (wr8 in-raw)) rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 16 "SetGreedy"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 17 "SetSharable"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 18 "SetRequirementByRevision"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 19 "GetRequirement"
  :outs ((out-raw (bytes #x24 4)))
  (sysh-zero-out out-raw 36) rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 20 "GetRevision"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 22 "GetAdditionalInfo"
  :buffers ((buf0 #x16))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 23 "SetKeptInSleep"
  :args ((in-raw (bytes #x1 1)))
  rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 24 "RegisterSocketDescriptor"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 25 "UnregisterSocketDescriptor"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::nifm::detail::IRequest" 26 "GetNetworkAccessStatus"
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::nifm::detail::IScanRequest" 4 "SetChannels"
  :buffers ((buf0 #x9))
  rc-ok)


;;; ---- ns (36 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::ns::detail::ISystemUpdateControl" 0 "HasDownloaded"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 1 "RequestCheckLatestUpdate"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysh-event-and-obj out-handle0 1 out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::ns::detail::ISystemUpdateControl" 2 "RequestDownloadLatestUpdate"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysh-event-and-obj out-handle0 1 out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::ns::detail::ISystemUpdateControl" 3 "GetDownloadProgress"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 4 "ApplyDownloadedUpdate"
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 5 "RequestPrepareCardUpdate"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysh-event-and-obj out-handle0 1 out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::ns::detail::ISystemUpdateControl" 6 "GetPrepareCardUpdateProgress"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 7 "HasPreparedCardUpdate"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 8 "ApplyCardUpdate"
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 9 "GetDownloadedEulaDataSize"
  :buffers ((buf0 #x15))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 10 "GetDownloadedEulaData"
  :buffers ((buf0 #x15) (buf1 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 11 "SetupCardUpdate"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 12 "GetPreparedCardUpdateEulaDataSize"
  :buffers ((buf0 #x15))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 13 "GetPreparedCardUpdateEulaData"
  :buffers ((buf0 #x15) (buf1 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 14 "SetupCardUpdateViaSystemUpdater"
  :args ((in-raw (bytes #x8 8)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 15 "HasReceived"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 16 "RequestReceiveSystemUpdate"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysh-event-and-obj out-handle0 1 out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::ns::detail::ISystemUpdateControl" 17 "GetReceiveProgress"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 18 "ApplyReceivedUpdate"
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 19 "GetReceivedEulaDataSize"
  :buffers ((buf0 #x15))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 20 "GetReceivedEulaData"
  :buffers ((buf0 #x15) (buf1 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 21 "SetupToReceiveSystemUpdate"
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateControl" 22 "RequestCheckLatestUpdateIncludesRebootlessUpdate"
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysh-event-and-obj out-handle0 1 out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 0 "GetBackgroundNetworkUpdateState"
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 1 "OpenSystemUpdateControl"
  :out-objects ((out-obj0 "nn::ns::detail::ISystemUpdateControl"))
  (sysmisc-give out-obj0 "nn::ns::detail::ISystemUpdateControl"))

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 2 "NotifyExFatDriverRequired"
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 3 "ClearExFatDriverStatusForDebug"
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 4 "RequestBackgroundNetworkUpdate"
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 5 "NotifyBackgroundNetworkUpdate"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 6 "NotifyExFatDriverDownloadedForDebug"
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 9 "GetSystemUpdateNotificationEventForContentDelivery"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 10 "NotifySystemUpdateForContentDelivery"
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 11 "PrepareShutdown"
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 16 "DestroySystemUpdateTask"
  rc-ok)

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 17 "RequestSendSystemUpdate"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysh-event-and-obj out-handle0 1 out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::ns::detail::ISystemUpdateInterface" 18 "GetSendSystemUpdateProgress"
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)


;;; ---- pcie (28 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::pcie::detail::ILoggedStateManager" 0 "GetLoggedState"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::pcie::detail::ILoggedStateManager" 1 "GetLoggedStateEvent"
  :args ((in-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::pcie::detail::IManager" 0 "RegisterClassDriver"
  :args ((in-raw (bytes #x18 8)))
  :handles ((handle0 copy))
  :out-handles ((out-handle0 copy))
  :out-objects ((out-obj0 "nn::pcie::detail::ISession"))
  (sysh-event-and-obj out-handle0 1 out-obj0 "nn::pcie::detail::ISession"))

(defipc-command "nn::pcie::detail::IManager" 1 "QueryFunctions"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 0 "QueryFunctions_2"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 1 "AcquireFunction"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::pcie::detail::ISession" 2 "ReleaseFunction"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 3 "GetFunctionState"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 4 "GetBarProfile"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x20 8)))
  (sysh-zero-out out-raw 32) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 5 "ReadConfig"
  :args ((in-raw (bytes #xC 4)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 6 "WriteConfig"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 7 "ReadBarRegion"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x22))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 8 "WriteBarRegion"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 9 "FindCapability"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 10 "FindExtendedCapability"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 11 "MapDma"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 12 "UnmapDmaByProcVa"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 13 "UnmapDmaByBusAddress"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 14 "GetDmaBusAddress"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 15 "GetDmaBusAddressRange"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::pcie::detail::ISession" 16 "SetDmaEnable"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 17 "AcquireIrq"
  :args ((in-raw (bytes #xC 4)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 18 "ReleaseIrq"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 19 "SetIrqEnable"
  :args ((in-raw (bytes #xC 4)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 20 "GetIrqEvent"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::pcie::detail::ISession" 21 "SetAspmEnable"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 22 "SetResetUponResumeEnable"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::pcie::detail::ISession" 23 "ResetFunction"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)


;;; ---- sprofile (22 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::sprofile::srv::IBgAgentContoller" 100 "RequestDefaultProfileDownload"
  rc-ok)

(defipc-command "nn::sprofile::srv::IProfileControllerForDebug" 2000 "Reset"
  rc-ok)

(defipc-command "nn::sprofile::srv::IProfileControllerForDebug" 2001 "GetRaw"
  :args ((in-raw (bytes #xE 2)))
  :outs ((out-raw (bytes #x10 8)))
  (sysh-zero-out out-raw 16) rc-ok)

(defipc-command "nn::sprofile::srv::IProfileImporter" 0 "ImportData"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::sprofile::srv::IProfileImporter" 1 "Commit"
  rc-ok)

(defipc-command "nn::sprofile::srv::IProfileImporter" 2 "ImportMetadata"
  :buffers ((buf0 #x15))
  rc-ok)

(defipc-command "nn::sprofile::srv::IProfileReader" 0 "GetSigned64"
  :args ((in-raw (bytes #xE 2)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::sprofile::srv::IProfileReader" 1 "GetUnsigned64"
  :args ((in-raw (bytes #xE 2)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::sprofile::srv::IProfileReader" 2 "GetSigned32"
  :args ((in-raw (bytes #xE 2)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::sprofile::srv::IProfileReader" 3 "GetUnsigned32"
  :args ((in-raw (bytes #xE 2)))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::sprofile::srv::IProfileReader" 4 "GetByte"
  :args ((in-raw (bytes #xE 2)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::sprofile::srv::IProfileUpdateObserver" 0 "Listen"
  :args ((in-raw (bytes #x7 1)))
  rc-ok)

(defipc-command "nn::sprofile::srv::IProfileUpdateObserver" 1 "Unlisten"
  :args ((in-raw (bytes #x7 1)))
  rc-ok)

(defipc-command "nn::sprofile::srv::IProfileUpdateObserver" 2 "GetEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::sprofile::srv::ISProfileBgAgentForSystemProcess" 100 "OpenBgAgentController"
  :out-objects ((out-obj0 "nn::sprofile::srv::IBgAgentContoller"))
  (sysmisc-give out-obj0 "nn::sprofile::srv::IBgAgentContoller"))

(defipc-command "nn::sprofile::srv::ISprofileServiceForBgAgent" 100 "OpenProfileImporter"
  :out-objects ((out-obj0 "nn::sprofile::srv::IProfileImporter"))
  (sysmisc-give out-obj0 "nn::sprofile::srv::IProfileImporter"))

(defipc-command "nn::sprofile::srv::ISprofileServiceForBgAgent" 200 "ReadMetadata"
  :buffers ((buf0 #x15) (buf1 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::sprofile::srv::ISprofileServiceForBgAgent" 201 "IsUpdateNeeded"
  :args ((in-raw (bytes #x7 1)))
  :outs ((out-raw (bytes #x1 1)))
  (sysh-zero-out out-raw 1) rc-ok)

(defipc-command "nn::sprofile::srv::ISprofileServiceForBgAgent" 2000 "Reset"
  rc-ok)

(defipc-command "nn::sprofile::srv::ISprofileServiceForSystemProcess" 100 "OpenProfileReader"
  :out-objects ((out-obj0 "nn::sprofile::srv::IProfileReader"))
  (sysmisc-give out-obj0 "nn::sprofile::srv::IProfileReader"))

(defipc-command "nn::sprofile::srv::ISprofileServiceForSystemProcess" 101 "OpenProfileUpdateObserver"
  :out-objects ((out-obj0 "nn::sprofile::srv::IProfileUpdateObserver"))
  (sysmisc-give out-obj0 "nn::sprofile::srv::IProfileUpdateObserver"))

(defipc-command "nn::sprofile::srv::ISprofileServiceForSystemProcess" 900 "OpenProfileControllerForDebug"
  :out-objects ((out-obj0 "nn::sprofile::srv::IProfileControllerForDebug"))
  (sysmisc-give out-obj0 "nn::sprofile::srv::IProfileControllerForDebug"))


;;; ---- ssl (49 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::ssl::sf::ISslConnection" 24 "GetVerifyCertErrors"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 28 "SetDtlsSocketDescriptor"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 29 "GetDtlsHandshakeTimeout"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 30 "SetPrivateOption"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 31 "SetSrtpCiphers"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 32 "GetSrtpCipher"
  :outs ((out-raw (bytes #x2 2)))
  (sysh-zero-out out-raw 2) rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 33 "ExportKeyingMaterial"
  :buffers ((buf0 #x6) (buf1 #x5) (buf2 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 34 "SetIoTimeout"
  :args ((in-raw (bytes #x4 4)))
  (setq *sh-ssl-timeout* (wr32 in-raw)) rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 35 "GetIoTimeout"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sh-ssl-timeout*) rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 36 "GetSessionTicket"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ssl::sf::ISslConnection" 37 "SetSessionTicket"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslContext" 6 "RemoveServerPki"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslContext" 7 "RemoveClientPki"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslContext" 9 "AddPolicyOid"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslContext" 10 "ImportCrl"
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ssl::sf::ISslContext" 11 "RemoveCrl"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslContext" 12 "ImportClientCertKeyPki"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ssl::sf::ISslContext" 13 "GeneratePrivateKeyAndCert"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6) (buf1 #x6) (buf2 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ssl::sf::ISslContextForSystem" 0 "SetOption"
  :args ((in-raw (bytes #x8 8)))
  (when (= (wr32 in-raw) 1) (setq *sh-ssl-sysobj-opt* (wr32 (+ in-raw 4)))) rc-ok)

(defipc-command "nn::ssl::sf::ISslContextForSystem" 1 "GetOption"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (if (= (wr32 in-raw) 1) *sh-ssl-sysobj-opt* 0)) rc-ok)

(defipc-command "nn::ssl::sf::ISslContextForSystem" 2 "CreateConnection"
  :out-objects ((out-obj0 "nn::ssl::sf::ISslConnection"))
  (sysmisc-give out-obj0 "nn::ssl::sf::ISslConnection"))

(defipc-command "nn::ssl::sf::ISslContextForSystem" 3 "GetConnectionCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ssl::sf::ISslContextForSystem" 4 "ImportServerPki"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ssl::sf::ISslContextForSystem" 5 "ImportClientPki"
  :buffers ((buf0 #x5) (buf1 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ssl::sf::ISslContextForSystem" 6 "RemoveServerPki"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslContextForSystem" 7 "RemoveClientPki"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslContextForSystem" 8 "RegisterInternalPki"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ssl::sf::ISslContextForSystem" 9 "AddPolicyOid"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslContextForSystem" 10 "ImportCrl"
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ssl::sf::ISslContextForSystem" 11 "RemoveCrl"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslContextForSystem" 12 "ImportClientCertKeyPki"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5) (buf1 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ssl::sf::ISslContextForSystem" 13 "GeneratePrivateKeyAndCert"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6) (buf1 #x6) (buf2 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::ssl::sf::ISslContextForSystem" 100 "CreateConnectionEx"
  :out-objects ((out-obj0 "nn::ssl::sf::ISslConnection"))
  (sysmisc-give out-obj0 "nn::ssl::sf::ISslConnection"))

(defipc-command "nn::ssl::sf::ISslService" 4 "DebugIoctl"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ssl::sf::ISslService" 7 "SetDebugOption"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslService" 8 "GetDebugOption"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ssl::sf::ISslService" 9 "ClearTls12FallbackFlag"
  rc-ok)

(defipc-command "nn::ssl::sf::ISslService" 10 "GetCertificateByIndex"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6) (buf1 #x6))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::ssl::sf::ISslService" 11 "GetTrustedCertificateCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ssl::sf::ISslServiceForSystem" 4 "DebugIoctl"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ssl::sf::ISslServiceForSystem" 7 "SetDebugOption"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::ssl::sf::ISslServiceForSystem" 8 "GetDebugOption"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::ssl::sf::ISslServiceForSystem" 9 "ClearTls12FallbackFlag"
  rc-ok)

(defipc-command "nn::ssl::sf::ISslServiceForSystem" 10 "GetCertificateByIndex"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6) (buf1 #x6))
  (sysmisc-zero-buf buf0 buf0-size) (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::ssl::sf::ISslServiceForSystem" 11 "GetTrustedCertificateCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::ssl::sf::ISslServiceForSystem" 100 "CreateContextForSystem"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::ssl::sf::ISslContextForSystem"))
  (sysmisc-give out-obj0 "nn::ssl::sf::ISslContextForSystem"))

(defipc-command "nn::ssl::sf::ISslServiceForSystem" 101 "SetThreadCoreMask"
  :args ((in-raw (bytes #x8 8)))
  (setq *sh-ssl-core-mask* (wr64 in-raw)) rc-ok)

(defipc-command "nn::ssl::sf::ISslServiceForSystem" 102 "GetThreadCoreMask"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sh-ssl-core-mask*) rc-ok)

(defipc-command "nn::ssl::sf::ISslServiceForSystem" 103 "VerifySignature"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5) (buf1 #x5) (buf2 #x5))
  rc-ok)


;;; ---- anif (41 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::anif::detail::ISfAssignedNetworkInterfaceService" 0 "AddSession"
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::anif::detail::ISfDriverService" 0 "OpenNetworkInterface"
  :buffers ((buf0 #x21))
  :out-objects ((out-obj0 "nn::anif::detail::ISfNetworkInterfaceService"))
  (sysmisc-give out-obj0 "nn::anif::detail::ISfNetworkInterfaceService"))

(defipc-command "nn::anif::detail::ISfDriverService" 128 "GetDriverInfo"
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::anif::detail::ISfDriverService" 129 "GetNetworkInterfaceList"
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::anif::detail::ISfDriverService" 130 "GetStateChangedEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::anif::detail::ISfDriverService" 131 "GetNetworkInterfaceListUpdatedEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::anif::detail::ISfDriverService" 384 "Ioctl"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::anif::detail::ISfDriverService" 385 "IoctlRead"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::anif::detail::ISfDriverService" 386 "IoctlWrite"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::anif::detail::ISfDriverService" 387 "IoctlReadWrite"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x21) (buf1 #x22))
  (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::anif::detail::ISfDriverService" 388 "IoctlSetHandle"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::anif::detail::ISfDriverService" 389 "IoctlGetHandle"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::anif::detail::ISfDriverServiceCreator" 0 "CreateDriverService"
  :out-objects ((out-obj0 "nn::anif::detail::ISfDriverService"))
  (sysmisc-give out-obj0 "nn::anif::detail::ISfDriverService"))

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 0 "Duplicate"
  :args ((in-raw (bytes #x1 1)))
  :out-objects ((out-obj0 "nn::anif::detail::ISfNetworkInterfaceService"))
  (sysmisc-give out-obj0 "nn::anif::detail::ISfNetworkInterfaceService"))

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 1 "BringUp"
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 2 "BringDown"
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 3 "StartCommunication"
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 4 "StopCommunication"
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 5 "CreateSharedMemory"
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 6 "DestroySharedMemory"
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 128 "GetNetworkInterfaceInfo"
  :outs ((out-raw (bytes #xB0 8)))
  (sysh-zero-out out-raw 176) rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 129 "GetStateChangedEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 130 "GetRxQueue"
  :outs ((out-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy) (out-handle1 copy) (out-handle2 copy))
  (sysh-zero-out out-raw 4) (sysh-events out-handle0 out-handle1 out-handle2))

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 131 "GetTxQueue"
  :outs ((out-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy) (out-handle1 copy) (out-handle2 copy))
  (sysh-zero-out out-raw 4) (sysh-events out-handle0 out-handle1 out-handle2))

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 256 "SetMacAddress"
  :args ((in-raw (bytes #x6 2)))
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 257 "SetMru"
  :args ((in-raw (bytes #x2 2)))
  (setq *sh-anif-mru* (wr16 in-raw)) rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 258 "SetMtu"
  :args ((in-raw (bytes #x2 2)))
  (setq *sh-anif-mtu* (wr16 in-raw)) rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 259 "SetFeatures"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 260 "SetMulticastFilter"
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 261 "SetRxBufferSize"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 262 "SetTxBufferSize"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 384 "Ioctl"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 385 "IoctlRead"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 386 "IoctlWrite"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 387 "IoctlReadWrite"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x21) (buf1 #x22))
  (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 388 "IoctlSetHandle"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::anif::detail::ISfNetworkInterfaceService" 389 "IoctlGetHandle"
  :args ((in-raw (bytes #x4 4)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::anif::detail::ISfUserService" 0 "Assign"
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::anif::detail::ISfAssignedNetworkInterfaceService"))
  (sysmisc-give out-obj0 "nn::anif::detail::ISfAssignedNetworkInterfaceService"))

(defipc-command "nn::anif::detail::ISfUserService" 128 "GetUserInfo"
  :outs ((out-raw (bytes #x9 1)))
  (sysh-zero-out out-raw 9) rc-ok)

(defipc-command "nn::anif::detail::ISfUserService" 129 "GetStateChangedEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::anif::detail::ISfUserServiceCreator" 0 "CreateUserService"
  :out-objects ((out-obj0 "nn::anif::detail::ISfUserService"))
  (sysmisc-give out-obj0 "nn::anif::detail::ISfUserService"))


;;; ---- bsdsocke (30 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 2 "CancelIf"
  :args ((pid pid) (in-raw (bytes #x30 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 6 "AddStaticArpEntry"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 7 "RemoveArpEntry"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 8 "LookupArpEntry"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 9 "LookupArpEntry2"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysh-zero-out out-raw 4) rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 10 "ClearArpEntries"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 11 "ClearArpEntries2"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 12 "PrintArpEntries"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 13 "Cmd13"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 14 "Cmd14"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 15 "Cmd15"
  :args ((pid pid))
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 16 "Cmd16"
  :args ((pid pid))
  :buffers ((buf0 #x5) (buf1 #x6))
  (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 17 "Cmd17"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 18 "Cmd18"
  :args ((pid pid))
  :buffers ((buf0 #x5) (buf1 #x6) (buf2 #x6) (buf3 #x6))
  (sysmisc-zero-buf buf1 buf1-size) (sysmisc-zero-buf buf2 buf2-size) (sysmisc-zero-buf buf3 buf3-size) rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 19 "Cmd19"
  :args ((pid pid))
  :buffers ((buf0 #x5) (buf1 #x6))
  (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 20 "Cmd20"
  :args ((pid pid))
  :buffers ((buf0 #x5) (buf1 #x6))
  (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 21 "Cmd21"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x6))
  (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 22 "Cmd22"
  :args ((pid pid))
  :buffers ((buf0 #x5) (buf1 #x6) (buf2 #x5))
  (sysmisc-zero-buf buf1 buf1-size) rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 23 "Cmd23"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 24 "Cmd24"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 50 "Cmd50"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 51 "Cmd51"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 52 "Cmd52"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 53 "Cmd53"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 54 "Cmd54"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 55 "Cmd55"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 56 "Cmd56"
  :args ((pid pid))
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 57 "Cmd57"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 58 "Cmd58"
  :args ((pid pid))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::bsdsocket::cfg::ServerInterface" 100 "Cmd100"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  rc-ok)


;;; ---- socket (19 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::socket::resolver::IResolver" 0 "SetDnsAddressesPrivateRequest"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::socket::resolver::IResolver" 1 "GetDnsAddressPrivateRequest"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size) rc-ok)

(defipc-command "nn::socket::resolver::IResolver" 7 "GetNameInfoRequest"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x6) (buf2 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf1 buf1-size) (sysmisc-zero-buf buf2 buf2-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::socket::resolver::IResolver" 13 "GetNameInfoRequestWithOptions"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5) (buf1 #x6) (buf2 #x6) (buf3 #x21))
  :outs ((out-raw (bytes #xC 4)))
  (sysmisc-zero-buf buf1 buf1-size) (sysmisc-zero-buf buf2 buf2-size) (sysh-zero-out out-raw 12) rc-ok)

(defipc-command "nn::socket::resolver::IResolver" 15 "ResolverGetOptionRequest"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5) (buf1 #x6))
  :outs ((out-raw (bytes #xC 4)))
  (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 12) rc-ok)

(defipc-command "nn::socket::sf::IClient" 28 "GetResourceStatistics"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x22) (buf1 #x21))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::socket::sf::IClient" 29 "RecvMMsg"
  :args ((in-raw (bytes #x20 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::socket::sf::IClient" 30 "SendMMsg"
  :args ((in-raw (bytes #xC 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::socket::sf::IClient" 34 "GetSocketStatistics"
  :args ((pid pid) (in-raw (bytes #x8 8)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::socket::sf::IClient" 35 "NifIoctl"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x21) (buf1 #x22))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf1 buf1-size) (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::socket::sf::IClient" 37 "SetSocketBufferAttribute"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::socket::sf::IClient" 38 "Cmd38"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x21))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::socket::sf::IClient" 39 "NoSfEventFd"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::socket::sf::IClient" 40 "ShutdownAllSockets_40"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x21))
  :outs ((out-raw (bytes #x8 8)))
  (sysh-zero-out out-raw 8) rc-ok)

(defipc-command "nn::socket::sf::IClient" 41 "Cmd41"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy) (out-handle1 copy) (out-handle2 copy) (out-handle3 copy) (out-handle4 copy) (out-handle5 copy))
  (sysh-zero-out out-raw 8) (sysh-events out-handle0 out-handle1 out-handle2 out-handle3 out-handle4 out-handle5))

(defipc-command "nn::socket::sf::IClient" 42 "SendMMsgNoMem"
  :buffers ((buf0 #x21) (buf1 #x21) (buf2 #x21) (buf3 #x21) (buf4 #x21) (buf5 #x21) (buf6 #x21) (buf7 #x21))
  :outs ((out-raw (bytes #x24 4)))
  (sysh-zero-out out-raw 36) rc-ok)

(defipc-command "nn::socket::sf::IClient" 43 "RecvMMsgNoMem"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x21) (buf1 #x22) (buf2 #x22) (buf3 #x22) (buf4 #x22) (buf5 #x22) (buf6 #x22) (buf7 #x22))
  :outs ((out-raw (bytes #x24 4)))
  (sysmisc-zero-buf buf1 buf1-size) (sysmisc-zero-buf buf2 buf2-size) (sysmisc-zero-buf buf3 buf3-size) (sysmisc-zero-buf buf4 buf4-size) (sysmisc-zero-buf buf5 buf5-size) (sysmisc-zero-buf buf6 buf6-size) (sysmisc-zero-buf buf7 buf7-size) (sysh-zero-out out-raw 36) rc-ok)

(defipc-command "nn::socket::sf::IClient" 200 "SetThreadCoreMask"
  :args ((in-raw (bytes #x8 8)))
  (setq *sh-sock-core-mask* (wr64 in-raw)) rc-ok)

(defipc-command "nn::socket::sf::IClient" 201 "GetThreadCoreMask"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sh-sock-core-mask*) rc-ok)
