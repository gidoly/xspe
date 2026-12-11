;;;; sysbatch_g.lisp - Batch G promoted Horizon IPC system services across nx and ounce.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; UNVERIFIED: HLE state and offline/default responses across 39 service families promoted from service/stubs.

(in-package :sys.horizon.service)

;;; ---- shared state -------------------------------------------------------------------------------

(declaim (type (unsigned-byte 8) *sg-fan-enabled* *sg-rtc-reset-on-shutdown* *sg-rtc-reset-det*
               *sg-rtc-alarm* *sg-tc-virt-en* *sg-ts-mode* *sg-spsm-shutdown* *sg-spsm-always-reboot*
               *sg-pwm-enabled* *sg-pin-sfio* *sg-pin-inen* *sg-reg-enabled* *sg-led-on*
               *sg-led-mode* *sg-uart-open*)
         (type (unsigned-byte 32) *sg-tc-virt-temp* *sg-ts-alert* *sg-ts-therm* *sg-spsm-wake-reason*
               *sg-hdcp-mode* *sg-pin-assign* *sg-pin-pull* *sg-pin-pm* *sg-pin-11*
               *sg-reg-uv* *sg-led-pulse-cnt* *sg-led-bright*)
         (type (unsigned-byte 64) *sg-rtc-last* *sg-spsm-alarm* *sg-pwm-period* *sg-pwm-duty*
               *sg-reg-hold* *sg-led-rise* *sg-led-fall* *sg-led-peak* *sg-led-pulse-int*
               *sg-led-breath*))

(defparameter *sg-fan-enabled* 1)
(defparameter *sg-rtc-reset-on-shutdown* 0)
(defparameter *sg-rtc-reset-det* 0)
(defparameter *sg-rtc-alarm* 0)
(defparameter *sg-tc-virt-en* 0)
(defparameter *sg-ts-mode* 0)
(defparameter *sg-spsm-shutdown* 0)
(defparameter *sg-spsm-always-reboot* 0)
(defparameter *sg-pwm-enabled* 0)
(defparameter *sg-pin-sfio* 0)
(defparameter *sg-pin-inen* 0)
(defparameter *sg-reg-enabled* 1)
(defparameter *sg-led-on* 0)
(defparameter *sg-led-mode* 0)
(defparameter *sg-uart-open* 0)

(defparameter *sg-tc-virt-temp* 35000)
(defparameter *sg-ts-alert* 85000)
(defparameter *sg-ts-therm* 95000)
(defparameter *sg-spsm-wake-reason* 0)
(defparameter *sg-hdcp-mode* 0)
(defparameter *sg-pin-assign* 0)
(defparameter *sg-pin-pull* 0)
(defparameter *sg-pin-pm* 0)
(defparameter *sg-pin-11* 0)
(defparameter *sg-reg-uv* 1000000)
(defparameter *sg-led-pulse-cnt* 0)
(defparameter *sg-led-bright* 100)

(defparameter *sg-rtc-last* 0)
(defparameter *sg-spsm-alarm* 0)
(defparameter *sg-pwm-period* 0)
(defparameter *sg-pwm-duty* 0)
(defparameter *sg-reg-hold* 0)
(defparameter *sg-led-rise* 0)
(defparameter *sg-led-fall* 0)
(defparameter *sg-led-peak* 0)
(defparameter *sg-led-pulse-int* 0)
(defparameter *sg-led-breath* 0)

(defun sysbatch-g-reset ()
  "reset Batch G system service state at boot (services-reset, hooks.lisp)"
  (setq *sg-fan-enabled* 1 *sg-rtc-reset-on-shutdown* 0 *sg-rtc-reset-det* 0
        *sg-rtc-alarm* 0 *sg-tc-virt-en* 0 *sg-ts-mode* 0 *sg-spsm-shutdown* 0
        *sg-spsm-always-reboot* 0 *sg-pwm-enabled* 0 *sg-pin-sfio* 0 *sg-pin-inen* 0
        *sg-reg-enabled* 1 *sg-led-on* 0 *sg-led-mode* 0 *sg-uart-open* 0
        *sg-tc-virt-temp* 35000 *sg-ts-alert* 85000 *sg-ts-therm* 95000
        *sg-spsm-wake-reason* 0 *sg-hdcp-mode* 0 *sg-pin-assign* 0 *sg-pin-pull* 0
        *sg-pin-pm* 0 *sg-pin-11* 0 *sg-reg-uv* 1000000 *sg-led-pulse-cnt* 0
        *sg-led-bright* 100 *sg-rtc-last* 0 *sg-spsm-alarm* 0 *sg-pwm-period* 0
        *sg-pwm-duty* 0 *sg-reg-hold* 0 *sg-led-rise* 0 *sg-led-fall* 0
        *sg-led-peak* 0 *sg-led-pulse-int* 0 *sg-led-breath* 0)
  nil)

(defmacro sysg-zero-out (var size)
  "zero SIZE bytes of output raw message VAR at macroexpand time via OUT-PUT"
  (let ((forms nil) (off 0) (rem size))
    (loop while (>= rem 8) do (push `(out-put (+ ,var ,off) 8 0) forms) (incf off 8) (decf rem 8))
    (loop while (>= rem 4) do (push `(out-put (+ ,var ,off) 4 0) forms) (incf off 4) (decf rem 4))
    (loop while (>= rem 2) do (push `(out-put (+ ,var ,off) 2 0) forms) (incf off 2) (decf rem 2))
    (when (= rem 1) (push `(out-put (+ ,var ,off) 1 0) forms))
    `(progn ,@(nreverse forms))))

;;; ---- chat (1 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::chat::IWebUserService" 1 "Cmd1"
  rc-ok)

;;; ---- fatalsrv (1 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::fatalsrv::IService" 3 "Cmd3"
  :args ((in-raw (bytes #x38 8)))
  rc-ok)

;;; ---- pcv (2 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::pcv::IArbitrationManager" 0 "ReleaseControl"
  rc-ok)

(defipc-command "nn::pcv::IImmediateManager" 0 "SetClockRate"
  rc-ok)

;;; ---- capmtp (2 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::capmtp::ICapmtpInterface" 4 "GetConnectionStateChangeEvent"
  :outs ((out-raw (bytes #x1 1)))
  (sysg-zero-out out-raw 1)
  rc-ok)

(defipc-command "nn::capmtp::ICapmtpInterface" 5 "IsEnabled"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

;;; ---- ovln (2 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::ovln::IReceiver" 3 "Receive"
  :outs ((out-raw (bytes #x80 8)))
  (sysg-zero-out out-raw 128)
  rc-ok)

(defipc-command "nn::ovln::IReceiver" 4 "ReceiveWithTick"
  :outs ((out-raw (bytes #x88 8)))
  (sysg-zero-out out-raw 136)
  rc-ok)

;;; ---- ldr (2 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::ldr::detail::IProcessManagerInterface" 0 "CreateProcess"
  :args ((in-raw (bytes #x10 8)))
  :handles ((handle0 copy))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::ldr::detail::IProcessManagerInterface" 1 "GetProgramInfo"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x1A))
  (sysmisc-zero-buf buf0 buf0-size)
  rc-ok)

;;; ---- err (2 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::err::context::IContextRegistrar" 0 "Complete"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::err::context::IWriterForApplication" 1 "CommitContext"
  :args ((in-raw (bytes #xC 4)))
  :buffers ((buf0 #x5))
  rc-ok)

;;; ---- dauth (3 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::dauth::detail::IService" 22 "LoadApplicationNetworkServiceClientConfigCache"
  :args ((in-raw (bytes #x18 8)))
  :buffers ((buf0 #x1A))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size)
  (sysg-zero-out out-raw 8)
  rc-ok)

(defipc-command "nn::dauth::detail::IService" 9000 "ImportVirtualClientCertificate"
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::dauth::detail::IService" 9010 "DeleteVirtualClientCertificate"
  rc-ok)

;;; ---- arp (5 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::arp::detail::IReader" 9998 "GetPreomiaApplicationLaunchProperty"
  rc-ok)

(defipc-command "nn::arp::detail::IReader" 9999 "GetPreomiaApplicationControlProperty"
  rc-ok)

(defipc-command "nn::arp::detail::IRegistrar" 2 "SetApplicationControlProperty"
  rc-ok)

(defipc-command "nn::arp::detail::IWriter" 3 "AcquireApplicationCertificateUpdater"
  :args ((in-raw (bytes #x8 8)))
  :out-objects ((out-obj0 "nn::arp::detail::IUpdater"))
  (sysmisc-give out-obj0 "nn::arp::detail::IUpdater"))

(defipc-command "nn::arp::detail::IWriter" 4 "RegisterApplicationControlProperty"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x15))
  rc-ok)

;;; ---- i2c (5 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::i2c::IManager" 2 "HasDevice"
  rc-ok)

(defipc-command "nn::i2c::IManager" 3 "HasDeviceForDev"
  rc-ok)

(defipc-command "nn::i2c::ISession" 0 "SendOld"
  rc-ok)

(defipc-command "nn::i2c::ISession" 1 "ReceiveOld"
  rc-ok)

(defipc-command "nn::i2c::ISession" 2 "ExecuteCommandListOld"
  rc-ok)

;;; ---- cec (5 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::cec::ICecManager" 3 "PerformAction"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::cec::ICecManager" 4 "QueryState"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x18 8)))
  (sysg-zero-out out-raw 24)
  rc-ok)

(defipc-command "nn::cec::ICecManager" 5 "OnSystemEvent"
  :outs ((out-raw (bytes #x20 8)))
  (sysg-zero-out out-raw 32)
  rc-ok)

(defipc-command "nn::cec::ICecManager" 6 "CancelCurrentCall"
  :outs ((out-raw (bytes #x8 8)))
  (sysg-zero-out out-raw 8)
  rc-ok)

(defipc-command "nn::cec::ICecManager" 100 "GetHdcpServiceObject"
  :out-objects ((out-obj0 "nn::hdcp::detail::IHdcpController"))
  (sysmisc-give out-obj0 "nn::hdcp::detail::IHdcpController"))

;;; ---- psc (5 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::psc::sf::IPmControl" 5 "PrintModuleInformation"
  rc-ok)

(defipc-command "nn::psc::sf::IPmModule" 1 "GetRequest"
  :outs ((out-raw (bytes #x8 8)))
  (sysg-zero-out out-raw 8)
  rc-ok)

(defipc-command "nn::psc::sf::IPmModule" 2 "Acknowledge"
  rc-ok)

(defipc-command "nn::psc::sf::IPmModule" 3 "Finalize"
  rc-ok)

(defipc-command "nn::psc::sf::IPmModule" 4 "AcknowledgeEx"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

;;; ---- fan (7 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::fan::detail::IController" 2 "GetActualRotationSpeedLevel"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (if (/= *sg-fan-enabled* 0) *fan-speed* 0))
  rc-ok)

(defipc-command "nn::fan::detail::IController" 3 "EnableFan"
  (setq *sg-fan-enabled* 1) rc-ok)

(defipc-command "nn::fan::detail::IController" 4 "DisableFan"
  (setq *sg-fan-enabled* 0) rc-ok)

(defipc-command "nn::fan::detail::IController" 5 "EnableFan_5"
  (setq *sg-fan-enabled* 1) rc-ok)

(defipc-command "nn::fan::detail::IController" 6 "DisableFan_6"
  (setq *sg-fan-enabled* 0) rc-ok)

(defipc-command "nn::fan::detail::IController" 7 "GetActualRotationSpeedLevel_7"
  rc-ok)

(defipc-command "nn::fan::detail::IManager" 1 "GetRpm"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (if (/= *sg-fan-enabled* 0) 3000 0)) rc-ok)

;;; ---- eupld (8 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::eupld::sf::IControl" 0 "SetUrl"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::eupld::sf::IControl" 1 "ImportCrt"
  rc-ok)

(defipc-command "nn::eupld::sf::IControl" 2 "ImportPki"
  rc-ok)

(defipc-command "nn::eupld::sf::IRequest" 1 "UploadAll"
  rc-ok)

(defipc-command "nn::eupld::sf::IRequest" 2 "UploadSelected"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::eupld::sf::IRequest" 3 "GetUploadStatus"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size)
  rc-ok)

(defipc-command "nn::eupld::sf::IRequest" 4 "CancelUpload"
  rc-ok)

(defipc-command "nn::eupld::sf::IRequest" 5 "GetResult"
  rc-ok)

;;; ---- news (8 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::news::detail::ipc::INewsService" 30110 "Cmd30110"
  :outs ((out-raw (bytes #x10 8)))
  (sysg-zero-out out-raw 16)
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30201 "CMd30201"
  :args ((in-raw (bytes #x2 2)))
  :outs ((out-raw (bytes #x1 1)))
  (sysg-zero-out out-raw 1)
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30210 "Cmd30210"
  :outs ((out-raw (bytes #x4 4)))
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30400 "DecodeArchiveFile"
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30500 "Cmd30500"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x9))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "xspe::stub::IObject"))
  (sysmisc-give out-obj0 "xspe::stub::IObject"))

(defipc-command "nn::news::detail::ipc::INewsService" 30900 "Cmd30900"
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30901 "Cmd30901"
  rc-ok)

(defipc-command "nn::news::detail::ipc::INewsService" 30902 "Cmd30902"
  rc-ok)

;;; ---- rtc (9 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::rtc::IRtcManager" 1 "SetTimeInSeconds"
  :args ((in-raw (bytes #x10 8)))
  (setq *sg-rtc-last* (wr64 (+ in-raw 8))) rc-ok)

(defipc-command "nn::rtc::IRtcManager" 2 "SetResetOnShutdown"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-rtc-reset-on-shutdown* (if (/= (wr8 (+ in-raw 4)) 0) 1 0)) rc-ok)

(defipc-command "nn::rtc::IRtcManager" 4 "ClearResetDetected"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-rtc-reset-det* 0) rc-ok)

(defipc-command "nn::rtc::IRtcManager" 10 "EnableAlarm"
  :args ((in-raw (bytes #x10 8)))
  (setq *sg-rtc-alarm* 1) rc-ok)

(defipc-command "nn::rtc::IRtcManager" 11 "DisableRtcAlarm"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-rtc-alarm* 0) rc-ok)

(defipc-command "nn::rtc::IRtcManager" 12 "Cmd12"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::rtc::IRtcManager" 13 "Cmd13"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x2 2)))
  (out-put out-raw 2 (logand *sg-rtc-alarm* #xFFFF)) rc-ok)

(defipc-command "nn::rtc::IRtcManager" 14 "Cmd14"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size)
  (sysg-zero-out out-raw 8)
  rc-ok)

(defipc-command "nn::rtc::IRtcManager" 15 "Cmd15"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

;;; ---- tc (11 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::tc::IManager" 1 "GetThermalEvent"
  rc-ok)

(defipc-command "nn::tc::IManager" 2 "IsActionAllowed"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::tc::IManager" 3 "EnableVirtualTemperature"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-tc-virt-en* 1) rc-ok)

(defipc-command "nn::tc::IManager" 4 "DisableVirtualTemperature"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-tc-virt-en* 0) rc-ok)

(defipc-command "nn::tc::IManager" 5 "SetVirtualTemperature"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-tc-virt-temp* (wr32 (+ in-raw 4))) rc-ok)

(defipc-command "nn::tc::IManager" 6 "EnableFanControl"
  (setq *tc-fan-ctrl* 1) rc-ok)

(defipc-command "nn::tc::IManager" 7 "DisableFanControl"
  (setq *tc-fan-ctrl* 0) rc-ok)

(defipc-command "nn::tc::IManager" 10 "LoadAndApplySettings"
  rc-ok)

(defipc-command "nn::tc::IManager" 11 "Cmd11"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::tc::IManager" 12 "Cmd12"
  :outs ((out-raw (bytes #x20 8)))
  (sysg-zero-out out-raw 32)
  rc-ok)

(defipc-command "nn::tc::IManager" 13 "Cmd13"
  :outs ((out-raw (bytes #x70 8)))
  (sysg-zero-out out-raw 112)
  rc-ok)

;;; ---- ts (11 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::ts::server::IMeasurementServer" 0 "GetTemperatureRange"
  rc-ok)

(defipc-command "nn::ts::server::IMeasurementServer" 1 "GetTemperature"
  rc-ok)

(defipc-command "nn::ts::server::IMeasurementServer" 2 "SetMeasurementMode"
  rc-ok)

(defipc-command "nn::ts::server::IMeasurementServer" 3 "GetTemperatureMilliC"
  rc-ok)

(defipc-command "nn::ts::server::IMeasurementServer" 4 "OpenSession_2"
  :out-objects ((out-obj0 "nn::ts::server::ISession"))
  (sysmisc-give out-obj0 "nn::ts::server::ISession"))

(defipc-command "nn::ts::server::ISession" 1 "Cmd1"
  rc-ok)

(defipc-command "nn::ts::server::ISession" 2 "SetMeasurementMode"
  :args ((in-raw (bytes #x1 1)))
  (setq *sg-ts-mode* (wr8 in-raw)) rc-ok)

(defipc-command "nn::ts::server::ISession" 3 "Cmd3"
  rc-ok)

(defipc-command "nn::ts::server::ISession" 5 "SetAlertThreshold"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-ts-alert* (wr32 in-raw)) rc-ok)

(defipc-command "nn::ts::server::ISession" 6 "SetThermThreshold"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-ts-therm* (wr32 in-raw)) rc-ok)

(defipc-command "nn::ts::server::ISession" 7 "GetTemperatureWithError"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 (if (/= *sg-tc-virt-en* 0) *sg-tc-virt-temp* 35000)) rc-ok)

;;; ---- mnpp (11 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::mnpp::detail::ipc::IServiceForSystem" 0 "Cmd0"
  :args ((in-raw (bytes #x18 8)))
  rc-ok)

(defipc-command "nn::mnpp::detail::ipc::IServiceForSystem" 10 "Cmd10"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::mnpp::detail::ipc::IServiceForSystem" 100 "Cmd100"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::mnpp::detail::ipc::IServiceForSystem" 200 "Cmd200"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size)
  rc-ok)

(defipc-command "nn::mnpp::detail::ipc::IServiceForSystem" 300 "Cmd300"
  rc-ok)

(defipc-command "nn::mnpp::detail::ipc::IServiceForSystem" 400 "Cmd400"
  rc-ok)

(defipc-command "nn::mnpp::detail::ipc::IServiceForWebBrowser" 0 "Cmd0"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5) (buf1 #x6))
  (sysmisc-zero-buf buf1 buf1-size)
  rc-ok)

(defipc-command "nn::mnpp::detail::ipc::IServiceForWebBrowser" 1 "Cmd1"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5) (buf1 #x5) (buf2 #x6))
  (sysmisc-zero-buf buf2 buf2-size)
  rc-ok)

(defipc-command "nn::mnpp::detail::ipc::IServiceForWebBrowser" 10 "Cmd10"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x1 1)))
  (sysmisc-zero-buf buf0 buf0-size)
  (sysg-zero-out out-raw 1)
  rc-ok)

(defipc-command "nn::mnpp::detail::ipc::IServiceForWebBrowser" 20 "Cmd20"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::mnpp::detail::ipc::IServiceForWebBrowser" 100 "Cmd100"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x5) (buf1 #x5) (buf2 #x6))
  (sysmisc-zero-buf buf2 buf2-size)
  rc-ok)

;;; ---- spsm (14 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::spsm::detail::IPowerStateInterface" 1 "EnterSleep"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::spsm::detail::IPowerStateInterface" 2 "GetLastWakeReason"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sg-spsm-wake-reason*) rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 3 "Shutdown"
  :args ((in-raw (bytes #x1 1)))
  (setq *sg-spsm-shutdown* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 6 "AnalyzeLogForLastSleepWakeSequence"
  :outs ((out-raw (bytes #x50 8)))
  (sysg-zero-out out-raw 80)
  rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 7 "ResetEventLog"
  rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 8 "AnalyzePerformanceLogForLastSleepWakeSequence"
  :buffers ((buf0 #x6))
  (sysmisc-zero-buf buf0 buf0-size)
  rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 9 "ChangeHomeButtonLongPressingTime"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 10 "PutErrorState"
  rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 11 "InvalidateCurrentHomeButtonPressing"
  rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 12 "EmulatePowerButtonPressedBriefly"
  rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 13 "EmulatePowerButtonPressedFor7Sec"
  rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 14 "SetAlwaysRebootFlag"
  :args ((in-raw (bytes #x1 1)))
  (setq *sg-spsm-always-reboot* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 15 "SetWakeReasonOverride"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-spsm-wake-reason* (wr32 in-raw)) rc-ok)

(defipc-command "nn::spsm::detail::IPowerStateInterface" 16 "SetWakeupAlarm"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-spsm-alarm* (wr64 in-raw)) rc-ok)

;;; ---- profiler (3 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::profiler::IProfiler" 0 "GetSystemEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::profiler::IProfiler" 1 "StartSignalingEvent"
  rc-ok)

(defipc-command "nn::profiler::IProfiler" 2 "StopSignalingEvent"
  rc-ok)

;;; ---- tcap (3 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::tcap::server::IManager" 0 "GetContinuousHighSkinTemperatureEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::tcap::server::IManager" 1 "SetOperationMode"
  rc-ok)

(defipc-command "nn::tcap::server::IManager" 2 "LoadAndApplySettings"
  rc-ok)

;;; ---- pcm (4 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::pcm::IManager" 0 "IsSupported"
  rc-ok)

(defipc-command "nn::pcm::IManager" 1 "ReadCurrentPower"
  rc-ok)

(defipc-command "nn::pcm::IManager" 2 "IsServiceEnabled"
  rc-ok)

(defipc-command "nn::pcm::IManager" 3 "ReadCurrentVoltage"
  rc-ok)

;;; ---- htc (4 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::htc::tenv::IService" 0 "GetVariable"
  rc-ok)

(defipc-command "nn::htc::tenv::IService" 1 "GetVariableLength"
  rc-ok)

(defipc-command "nn::htc::tenv::IService" 2 "WaitUntilVariableAvailable"
  rc-ok)

(defipc-command "nn::htc::tenv::IServiceManager" 0 "GetServiceInterface"
  :out-objects ((out-obj0 "nn::htc::tenv::IService"))
  (sysmisc-give out-obj0 "nn::htc::tenv::IService"))

;;; ---- hdcp (4 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::hdcp::detail::IHdcpController" 0 "GetHdcpStateTransitionEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::hdcp::detail::IHdcpController" 1 "GetHdcpAuthenticationState"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 1) rc-ok)

(defipc-command "nn::hdcp::detail::IHdcpController" 2 "SetCurrentHdcpMode"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-hdcp-mode* (wr32 in-raw)) rc-ok)

(defipc-command "nn::hdcp::detail::IHdcpController" 3 "GetCurrentHdcpMode"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sg-hdcp-mode*) rc-ok)

;;; ---- sasbus (7 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::sasbus::IManager" 0 "OpenSession_4"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::sasbus::ISession"))
  (sysmisc-give out-obj0 "nn::sasbus::ISession"))

(defipc-command "nn::sasbus::ISession" 0 "Send_3"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::sasbus::ISession" 1 "Receive_3"
  :args ((in-raw (bytes #x1 1)))
  :buffers ((buf0 #x22))
  (sysmisc-zero-buf buf0 buf0-size)
  rc-ok)

(defipc-command "nn::sasbus::ISession" 2 "StartPeriodicReceiveMode"
  :args ((in-raw (bytes #x18 8)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::sasbus::ISession" 3 "StopPeriodicReceiveMode"
  rc-ok)

(defipc-command "nn::sasbus::ISession" 4 "Cmd4"
  :args ((in-raw (bytes #x10 8)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::sasbus::ISession" 5 "Cmd5"
  rc-ok)

;;; ---- fgm (8 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::fgm::sf::IDebugger" 0 "Initialize_3"
  rc-ok)

(defipc-command "nn::fgm::sf::IDebugger" 1 "Read"
  rc-ok)

(defipc-command "nn::fgm::sf::IDebugger" 2 "Cancel_2"
  rc-ok)

(defipc-command "nn::fgm::sf::IRequest" 0 "Initialize_2"
  rc-ok)

(defipc-command "nn::fgm::sf::IRequest" 1 "Set"
  rc-ok)

(defipc-command "nn::fgm::sf::IRequest" 2 "Get"
  rc-ok)

(defipc-command "nn::fgm::sf::IRequest" 3 "Cancel"
  rc-ok)

(defipc-command "nn::fgm::sf::ISession" 0 "Initialize"
  rc-ok)

;;; ---- dp2hdmi (10 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::dp2hdmi::detail::IDp2hdmiController" 0 "GetFirmwareVersion"
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 4 1) (out-put (+ out-raw 4) 4 0) (out-put (+ out-raw 8) 8 0) rc-ok)

(defipc-command "nn::dp2hdmi::detail::IDp2hdmiController" 1 "GetAvailableFirmwareVersion"
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 4 1) (out-put (+ out-raw 4) 4 0) (out-put (+ out-raw 8) 8 0) rc-ok)

(defipc-command "nn::dp2hdmi::detail::IDp2hdmiController" 2 "CheckFirmwareUpdateRequired"
  :outs ((out-raw (bytes #x4 4)))
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::dp2hdmi::detail::IDp2hdmiController" 3 "StartFirmwareUpdate"
  rc-ok)

(defipc-command "nn::dp2hdmi::detail::IDp2hdmiController" 4 "StartFirmwareUpdateWithSpecifiedImage"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::dp2hdmi::detail::IDp2hdmiController" 5 "GetFirmwareUpdateState"
  :outs ((out-raw (bytes #x10 8)))
  (sysg-zero-out out-raw 16)
  rc-ok)

(defipc-command "nn::dp2hdmi::detail::IDp2hdmiController" 6 "ResetDevice"
  rc-ok)

(defipc-command "nn::dp2hdmi::detail::IDp2hdmiController" 7 "StartBootFirmwareUpdate"
  rc-ok)

(defipc-command "nn::dp2hdmi::detail::IDp2hdmiController" 8 "StartBootFirmwareUpdateWithSpecifiedImage"
  :args ((in-raw (bytes #x4 4)))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::dp2hdmi::detail::IDp2hdmiController" 9 "GetBootFirmwareVersion"
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 4 1) (out-put (+ out-raw 4) 4 0) (out-put (+ out-raw 8) 8 0) rc-ok)

;;; ---- pwm (11 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::pwm::IChannelSession" 0 "SetPeriod"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-pwm-period* (wr64 in-raw)) rc-ok)

(defipc-command "nn::pwm::IChannelSession" 1 "GetPeriod"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sg-pwm-period*) rc-ok)

(defipc-command "nn::pwm::IChannelSession" 2 "SetDuty"
  rc-ok)

(defipc-command "nn::pwm::IChannelSession" 3 "GetDuty"
  rc-ok)

(defipc-command "nn::pwm::IChannelSession" 4 "SetEnabled"
  :args ((in-raw (bytes #x1 1)))
  (setq *sg-pwm-enabled* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::pwm::IChannelSession" 5 "GetEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sg-pwm-enabled*) rc-ok)

(defipc-command "nn::pwm::IChannelSession" 6 "SetDutyCycle"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-pwm-duty* (wr64 in-raw)) rc-ok)

(defipc-command "nn::pwm::IChannelSession" 7 "GetDutyCycle"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sg-pwm-duty*) rc-ok)

(defipc-command "nn::pwm::IManager" 0 "OpenSessionForDev"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::pwm::IChannelSession"))
  (sysmisc-give out-obj0 "nn::pwm::IChannelSession"))

(defipc-command "nn::pwm::IManager" 1 "OpenSession"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::pwm::IChannelSession"))
  (sysmisc-give out-obj0 "nn::pwm::IChannelSession"))

(defipc-command "nn::pwm::IManager" 2 "OpenSession2_3"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::pwm::IChannelSession"))
  (sysmisc-give out-obj0 "nn::pwm::IChannelSession"))

;;; ---- eth (12 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::eth::sf::IEthInterface" 0 "Initialize"
  rc-ok)

(defipc-command "nn::eth::sf::IEthInterface" 1 "Cancel"
  rc-ok)

(defipc-command "nn::eth::sf::IEthInterface" 2 "GetResult"
  rc-ok)

(defipc-command "nn::eth::sf::IEthInterface" 3 "GetMediaList"
  rc-ok)

(defipc-command "nn::eth::sf::IEthInterface" 4 "SetMediaType"
  rc-ok)

(defipc-command "nn::eth::sf::IEthInterface" 5 "GetMediaType"
  rc-ok)

(defipc-command "nn::eth::sf::IEthInterface" 6 "GetMacAddress"
  rc-ok)

(defipc-command "nn::eth::sf::IEthInterfaceGroup" 0 "GetReadableHandle"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::eth::sf::IEthInterfaceGroup" 1 "Cancel"
  rc-ok)

(defipc-command "nn::eth::sf::IEthInterfaceGroup" 2 "GetResult"
  rc-ok)

(defipc-command "nn::eth::sf::IEthInterfaceGroup" 3 "GetInterfaceList"
  rc-ok)

(defipc-command "nn::eth::sf::IEthInterfaceGroup" 4 "GetInterfaceCount"
  rc-ok)

;;; ---- pinmux (14 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::pinmux::IManager" 0 "OpenSession_3"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::pinmux::ISession"))
  (sysmisc-give out-obj0 "nn::pinmux::ISession"))

(defipc-command "nn::pinmux::ISession" 0 "SetPinAssignment"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-pin-assign* (wr32 in-raw)) rc-ok)

(defipc-command "nn::pinmux::ISession" 1 "GetPinAssignment"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sg-pin-assign*) rc-ok)

(defipc-command "nn::pinmux::ISession" 2 "SetPinAssignmentForHardwareTest"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::pinmux::ISession" 3 "SetSfioConfiguration"
  :args ((in-raw (bytes #x1 1)))
  (setq *sg-pin-sfio* (wr8 in-raw)) rc-ok)

(defipc-command "nn::pinmux::ISession" 4 "GetSfioConfiguration"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sg-pin-sfio*) rc-ok)

(defipc-command "nn::pinmux::ISession" 5 "SetInputEnableConfiguration"
  :args ((in-raw (bytes #x1 1)))
  (setq *sg-pin-inen* (wr8 in-raw)) rc-ok)

(defipc-command "nn::pinmux::ISession" 6 "GetInputEnableConfiguration"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sg-pin-inen*) rc-ok)

(defipc-command "nn::pinmux::ISession" 7 "SetPullConfiguration"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-pin-pull* (wr32 in-raw)) rc-ok)

(defipc-command "nn::pinmux::ISession" 8 "GetPullConfiguration"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sg-pin-pull*) rc-ok)

(defipc-command "nn::pinmux::ISession" 9 "SetPmConfiguration"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-pin-pm* (wr32 in-raw)) rc-ok)

(defipc-command "nn::pinmux::ISession" 10 "GetPmConfiguration"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sg-pin-pm*) rc-ok)

(defipc-command "nn::pinmux::ISession" 11 "Cmd11"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-pin-11* (wr32 in-raw)) rc-ok)

(defipc-command "nn::pinmux::ISession" 12 "Cmd12"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sg-pin-11*) rc-ok)

;;; ---- regulato (14 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::regulator::IRegulatorManager" 0 "OpenSession_2"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::regulator::IRegulatorSession"))
  (sysmisc-give out-obj0 "nn::regulator::IRegulatorSession"))

(defipc-command "nn::regulator::IRegulatorManager" 1 "GetRegulatorStateTable"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size)
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::regulator::IRegulatorManager" 2 "GetRegulatorStateTableUpdateEvent"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::regulator::IRegulatorManager" 3 "GetRegulatorStateTableCount"
  :outs ((out-raw (bytes #x4 4)))
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::regulator::IRegulatorSession" 0 "RequestOutput"
  :args ((in-raw (bytes #x1 1)))
  (setq *sg-reg-enabled* (if (/= (wr8 in-raw) 0) 1 0)) rc-ok)

(defipc-command "nn::regulator::IRegulatorSession" 1 "CancelOutputRequest"
  (setq *sg-reg-enabled* 0) rc-ok)

(defipc-command "nn::regulator::IRegulatorSession" 2 "IsOutputEnabled"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sg-reg-enabled*) rc-ok)

(defipc-command "nn::regulator::IRegulatorSession" 3 "GetVoltageRangeInMicroVolt"
  :outs ((out-raw (bytes #xC 4)))
  (out-put out-raw 4 500000) (out-put (+ out-raw 4) 4 1500000) (out-put (+ out-raw 8) 4 12500) rc-ok)

(defipc-command "nn::regulator::IRegulatorSession" 4 "GetVoltageInMicroVolt"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sg-reg-uv*) rc-ok)

(defipc-command "nn::regulator::IRegulatorSession" 5 "RequestVoltageInMicroVolt"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-reg-uv* (wr32 in-raw)) rc-ok)

(defipc-command "nn::regulator::IRegulatorSession" 6 "CancelVoltageRequest"
  rc-ok)

(defipc-command "nn::regulator::IRegulatorSession" 7 "GetMinimumOffStateHoldTime"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sg-reg-hold*) rc-ok)

(defipc-command "nn::regulator::IRegulatorSession" 8 "RequestMinimumOffStateHoldTime"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-reg-hold* (wr64 in-raw)) rc-ok)

(defipc-command "nn::regulator::IRegulatorSession" 9 "CancelMinimumOffStateHoldTimeRequest"
  rc-ok)

;;; ---- avm (14 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::avm::srv::IAvmService" 100 "GetHighestAvailableVersion"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 101 "GetHighestRequiredVersion"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 102 "GetVersionListEntry"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x10 8)))
  (sysg-zero-out out-raw 16)
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 103 "GetVersionListImporter"
  :out-objects ((out-obj0 "nn::avm::srv::IVersionListImporter"))
  (sysmisc-give out-obj0 "nn::avm::srv::IVersionListImporter"))

(defipc-command "nn::avm::srv::IAvmService" 200 "GetLaunchRequiredVersion"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 202 "UpgradeLaunchRequiredVersion"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 203 "Cmd203"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x8 8)))
  (sysg-zero-out out-raw 8)
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 1000 "PushLaunchVersion"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 1001 "ListVersionList"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size)
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 1002 "ListRequiredVersion"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size)
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::avm::srv::IAvmService" 1003 "Cmd1003"
  rc-ok)

(defipc-command "nn::avm::srv::IVersionListImporter" 0 "SetTimestamp"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::avm::srv::IVersionListImporter" 1 "PushEntries"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::avm::srv::IVersionListImporter" 2 "Flush"
  rc-ok)

;;; ---- imf (15 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::imf::IClientService" 0 "CreateSession"
  :args ((pid pid) (in-raw (bytes #x10 8)))
  :handles ((handle0 copy))
  :out-objects ((out-obj0 "nn::imf::ISession"))
  :unsorted t
  (sysmisc-give out-obj0 "nn::imf::ISession"))

(defipc-command "nn::imf::ISession" 0 "ReadMessage"
  :outs ((out-raw (bytes #x38 8)))
  (sysg-zero-out out-raw 56)
  rc-ok)

(defipc-command "nn::imf::ISession" 4 "SetSelection"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::imf::ISession" 8 "ReadText"
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size)
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::imf::ISession" 9 "WriteText"
  :buffers ((buf0 #x5))
  :outs ((out-raw (bytes #x4 4)))
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::imf::ISession" 10 "Cmd10"
  :args ((in-raw (bytes #x4 4)))
  :buffers ((buf0 #x6))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size)
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::imf::ISession" 11 "TerminateComposition"
  rc-ok)

(defipc-command "nn::imf::ISession" 20 "EnableUserWords"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::imf::ISession" 21 "DisableUserWords"
  rc-ok)

(defipc-command "nn::imf::ISession" 22 "SetUserWords"
  :buffers ((buf0 #x5))
  rc-ok)

(defipc-command "nn::imf::ISession" 24 "EnableAdditionalDictionaries"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::imf::ISession" 25 "DisableAdditionalDictionaries"
  rc-ok)

(defipc-command "nn::imf::ISession" 26 "SetAdditionalDictionaries"
  :buffers ((buf0 #x5) (buf1 #x5))
  rc-ok)

(defipc-command "nn::imf::ISession" 27 "Cmd27"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x5))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::imf::ISession" 44 "PassHidStateSet"
  :buffers ((buf0 #x6) (buf1 #x5))
  (sysmisc-zero-buf buf0 buf0-size)
  rc-ok)

;;; ---- hidbus (17 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::hidbus::IHidbusServer" 1 "GetBusHandle"
  :args ((in-raw (bytes #x18 8)))
  :outs ((out-raw (bytes #x10 8)))
  (out-put out-raw 8 1) (out-put (+ out-raw 8) 8 0) rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 2 "IsExternalDeviceConnected"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 0) rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 3 "Initialize"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 4 "Finalize"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 5 "EnableExternalDevice"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 6 "GetExternalDeviceId"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 7 "SendCommandAsync"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x21))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 8 "GetSendCommandAsynceResult"
  :args ((in-raw (bytes #x8 8)))
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x4 4)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 4 0) rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 9 "SetEventForSendCommandAsycResult"
  :args ((in-raw (bytes #x8 8)))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::hidbus::IHidbusServer" 10 "GetSharedMemoryHandle"
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::hidbus::IHidbusServer" 11 "EnableJoyPollingReceiveMode"
  :args ((in-raw (bytes #x10 8)))
  :buffers ((buf0 #x21))
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 12 "DisableJoyPollingReceiveMode"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 13 "GetPollingData"
  rc-ok)

(defipc-command "nn::hidbus::IHidbusServer" 14 "SetStatusManagerType"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusSystemServer" 500 "SetAppletResourceUserId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusSystemServer" 501 "RegisterAppletResourceUserId"
  :args ((in-raw (bytes #x10 8)))
  rc-ok)

(defipc-command "nn::hidbus::IHidbusSystemServer" 502 "UnregisterAppletResourceUserId"
  :args ((in-raw (bytes #x8 8)))
  rc-ok)

;;; ---- uart (20 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::uart::IManager" 0 "HasPort"
  rc-ok)

(defipc-command "nn::uart::IManager" 1 "HasPortForDev"
  rc-ok)

(defipc-command "nn::uart::IManager" 2 "IsSupportedBaudRate"
  rc-ok)

(defipc-command "nn::uart::IManager" 3 "IsSupportedBaudRateForDev"
  rc-ok)

(defipc-command "nn::uart::IManager" 4 "IsSupportedFlowControlMode"
  rc-ok)

(defipc-command "nn::uart::IManager" 5 "IsSupportedFlowControlModeForDev"
  rc-ok)

(defipc-command "nn::uart::IManager" 6 "CreatePortSession"
  :out-objects ((out-obj0 "nn::uart::IPortSession"))
  (sysmisc-give out-obj0 "nn::uart::IPortSession"))

(defipc-command "nn::uart::IManager" 7 "IsSupportedPortEvent"
  rc-ok)

(defipc-command "nn::uart::IManager" 8 "IsSupportedPortEventForDev"
  rc-ok)

(defipc-command "nn::uart::IManager" 9 "IsSupportedDeviceVariation"
  rc-ok)

(defipc-command "nn::uart::IManager" 10 "IsSupportedDeviceVariationForDev"
  rc-ok)

(defipc-command "nn::uart::IPortSession" 0 "OpenPort"
  :args ((in-raw (bytes #x28 8)))
  :handles ((handle0 copy) (handle1 copy))
  :outs ((out-raw (bytes #x1 1)))
  (setq *sg-uart-open* 1) (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::uart::IPortSession" 1 "OpenPortForDev"
  :args ((in-raw (bytes #x28 8)))
  :handles ((handle0 copy) (handle1 copy))
  :outs ((out-raw (bytes #x1 1)))
  (setq *sg-uart-open* 1) (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::uart::IPortSession" 2 "GetWritableLength"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 4096) rc-ok)

(defipc-command "nn::uart::IPortSession" 3 "Send_2"
  :buffers ((buf0 #x21))
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 buf0-size) rc-ok)

(defipc-command "nn::uart::IPortSession" 4 "GetReadableLength"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 0) rc-ok)

(defipc-command "nn::uart::IPortSession" 5 "Receive_2"
  :buffers ((buf0 #x22))
  :outs ((out-raw (bytes #x8 8)))
  (sysmisc-zero-buf buf0 buf0-size) (out-put out-raw 8 0) rc-ok)

(defipc-command "nn::uart::IPortSession" 6 "BindPortEvent"
  :args ((in-raw (bytes #x10 8)))
  :outs ((out-raw (bytes #x1 1)))
  :out-handles ((out-handle0 copy))
  (out-put out-raw 1 1) (sysmisc-event out-handle0 0))

(defipc-command "nn::uart::IPortSession" 7 "UnbindPortEvent"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 1) rc-ok)

(defipc-command "nn::uart::IPortSession" 8 "OpenPort2"
  :args ((in-raw (bytes #x28 8)))
  :handles ((handle0 copy) (handle1 copy))
  rc-ok)

;;; ---- xcd (22 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::xcd::detail::ISystemServer" 0 "GetDataFormat"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 1 "SetDataFormat"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 2 "GetMcuState"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 3 "SetMcuState"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 4 "GetMcuVersionForNfc"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 5 "CheckNfcDevicePower"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 6 "SetMcuStateImmediate"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 10 "SetNfcEvent"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 11 "GetNfcInfo"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 12 "StartNfcDiscovery"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 13 "StopNfcDiscovery"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 14 "StartNtagRead"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 15 "StartNtagWrite"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 16 "SendNfcRawData"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 17 "RegisterMifareKey"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 18 "ClearMifareKey"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 19 "StartMifareRead"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 20 "StartMifareWrite"
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 101 "GetAwakeTriggerReasonForLeftRail"
  :outs ((out-raw (bytes #x8 8)))
  (sysg-zero-out out-raw 8)
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 102 "GetAwakeTriggerReasonForRightRail"
  :outs ((out-raw (bytes #x8 8)))
  (sysg-zero-out out-raw 8)
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 103 "GetAwakeTriggerBatteryLevelTransitionForLeftRail"
  :outs ((out-raw (bytes #x3 1)))
  (sysg-zero-out out-raw 3)
  rc-ok)

(defipc-command "nn::xcd::detail::ISystemServer" 104 "GetAwakeTriggerBatteryLevelTransitionForRightRail"
  :outs ((out-raw (bytes #x3 1)))
  (sysg-zero-out out-raw 3)
  rc-ok)

;;; ---- led (23 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::led::detail::IController" 0 "StartLighting"
  (setq *sg-led-on* 1) rc-ok)

(defipc-command "nn::led::detail::IController" 1 "StopLighting"
  (setq *sg-led-on* 0) rc-ok)

(defipc-command "nn::led::detail::IController" 2 "SetLightingMode"
  :args ((in-raw (bytes #x1 1)))
  (setq *sg-led-mode* (wr8 in-raw)) rc-ok)

(defipc-command "nn::led::detail::IController" 3 "GetLightingMode"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sg-led-mode*) rc-ok)

(defipc-command "nn::led::detail::IController" 4 "IsLighting"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sg-led-on*) rc-ok)

(defipc-command "nn::led::detail::IController" 5 "SetRisingTime"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-led-rise* (wr64 in-raw)) rc-ok)

(defipc-command "nn::led::detail::IController" 6 "GetRisingTime"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sg-led-rise*) rc-ok)

(defipc-command "nn::led::detail::IController" 7 "SetFallingTime"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-led-fall* (wr64 in-raw)) rc-ok)

(defipc-command "nn::led::detail::IController" 8 "GetFallingTime"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sg-led-fall*) rc-ok)

(defipc-command "nn::led::detail::IController" 9 "SetPeakTime"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-led-peak* (wr64 in-raw)) rc-ok)

(defipc-command "nn::led::detail::IController" 10 "GetPeakTime"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sg-led-peak*) rc-ok)

(defipc-command "nn::led::detail::IController" 11 "SetPulseInterval"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-led-pulse-int* (wr64 in-raw)) rc-ok)

(defipc-command "nn::led::detail::IController" 12 "GetPulseInterval"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sg-led-pulse-int*) rc-ok)

(defipc-command "nn::led::detail::IController" 13 "SetPulseCount"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-led-pulse-cnt* (wr32 in-raw)) rc-ok)

(defipc-command "nn::led::detail::IController" 14 "GetPulseCount"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sg-led-pulse-cnt*) rc-ok)

(defipc-command "nn::led::detail::IController" 15 "GetMaxPulseCount"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 255) rc-ok)

(defipc-command "nn::led::detail::IController" 16 "SetBreathInterval"
  :args ((in-raw (bytes #x8 8)))
  (setq *sg-led-breath* (wr64 in-raw)) rc-ok)

(defipc-command "nn::led::detail::IController" 17 "GetBreathInterval"
  :outs ((out-raw (bytes #x8 8)))
  (out-put out-raw 8 *sg-led-breath*) rc-ok)

(defipc-command "nn::led::detail::IController" 18 "SetConstantBrightness"
  :args ((in-raw (bytes #x4 4)))
  (setq *sg-led-bright* (wr32 in-raw)) rc-ok)

(defipc-command "nn::led::detail::IController" 19 "GetConstantBrightness"
  :outs ((out-raw (bytes #x4 4)))
  (out-put out-raw 4 *sg-led-bright*) rc-ok)

(defipc-command "nn::led::detail::IController" 20 "GetBreathingStatus"
  :outs ((out-raw (bytes #x1 1)))
  (out-put out-raw 1 *sg-led-on*) rc-ok)

(defipc-command "nn::led::detail::IController" 21 "UnregisterPwmChannel"
  rc-ok)

(defipc-command "nn::led::detail::IManager" 0 "OpenController"
  :args ((in-raw (bytes #x4 4)))
  :out-objects ((out-obj0 "nn::led::detail::IController"))
  (sysmisc-give out-obj0 "nn::led::detail::IController"))

;;; ---- appletdr (20 commands) [UNVERIFIED] --------------------------------

(defipc-command "nn::appletdraw::sfif::IAppletSession" 3 "Cmd3"
  :handles ((handle0 copy))
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 10 "Cmd10"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 11 "Cmd11"
  :args ((in-raw (bytes #x4 4)))
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 12 "Cmd12"
  :args ((in-raw (bytes #x8 8)))
  :outs ((out-raw (bytes #x4 4)))
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 13 "Cmd13"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x4 4)))
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 15 "Cmd15"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #xC 4)))
  (sysg-zero-out out-raw 12)
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 16 "Cmd16"
  :outs ((out-raw (bytes #x4 4)))
  (sysg-zero-out out-raw 4)
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 17 "Cmd17"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysg-zero-out out-raw 8)
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 18 "Cmd18"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x10 8)))
  (sysg-zero-out out-raw 16)
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 19 "Cmd19"
  :outs ((out-raw (bytes #x8 8)))
  (sysg-zero-out out-raw 8)
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 21 "Cmd21"
  :outs ((out-raw (bytes #x40 8)))
  (sysg-zero-out out-raw 64)
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 22 "Cmd22"
  :args ((in-raw (bytes #x20 8)))
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 23 "Cmd23"
  :outs ((out-raw (bytes #xC8 8)))
  (sysg-zero-out out-raw 200)
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 24 "Cmd24"
  :buffers ((buf0 #x16))
  (sysmisc-zero-buf buf0 buf0-size)
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 31 "GetFrameBufferInfo"
  :outs ((out-raw (bytes #x28 8)))
  (sysg-zero-out out-raw 40)
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 8001 "GetFrameBufferInfoForDebug"
  :outs ((out-raw (bytes #x28 8)))
  (sysg-zero-out out-raw 40)
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 8003 "Cmd8003"
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IAppletSession" 8004 "Cmd8004"
  :args ((in-raw (bytes #x4 4)))
  :outs ((out-raw (bytes #x8 8)))
  (sysg-zero-out out-raw 8)
  rc-ok)

(defipc-command "nn::appletdraw::sfif::IResourceSession" 10 "Cmd10"
  :args ((in-raw (bytes #x10 8)))
  :handles ((handle0 copy))
  :out-handles ((out-handle0 copy))
  (sysmisc-event out-handle0 0))

(defipc-command "nn::appletdraw::sfif::IResourceSession" 11 "Cmd11"
  rc-ok)
