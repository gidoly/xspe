;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; The PS5's game-facing library functions with no known use by the games run so far (user's decision,
;;;; 2026-12-10: only the functions a game imports get behaviour; the rest are stubs). Each is a defhle-todo
;;;; (logged at its first call, returns 0). Written once by a throwaway script from the NID lists
;;;; (src/os/orbis/gen/nids.lisp); from then on edited by hand: give a function behaviour in its library's file,
;;;; where its registration wins over this one (register-hle), and remove it here.
;;;; Loaded last before dispatch.lisp, so a real definition elsewhere is registered first and keeps its name.

(in-package :os.orbis)

(defhle-todo "libSceAc3Enc"
  "sceAc3EncCreateEncoder" :ret :i32 :args ((handle :addr) (param :addr) (status :addr))
  "sceAc3EncDeleteEncoder" :ret :i32 :args ((handle :i32))
  "sceAc3EncEncode" :ret :i32 :args ((handle :i32))
  "sceAc3EncEncodeAsync" :ret :i32 :args ((handle :i32))
  "sceAc3EncFlush" :ret :i32 :args ((handle :i32))
  "sceAc3EncIsEncoding" :ret :i32 :args ()
  "sceAc3EncWaitEncode" :ret :i32 :args ())

(defhle-todo "libSceAcm"
  "#+GEfQURRfNQ" :ret :i32 :args ()
  "#+v8StWu8ce0" :ret :i32 :args ()
  "#05vZ-d35iOU" :ret :i32 :args ()
  "#29f5DNJTpME" :ret :i32 :args ()
  "#2IuXRVnP+E4" :ret :i32 :args ()
  "#3odf3m8-sTA" :ret :i32 :args ()
  "#3ukt3-zPLo4" :ret :i32 :args ()
  "#3v8OJlWuVoI" :ret :i32 :args ()
  "#7aoLbYKdti0" :ret :i32 :args ()
  "#9+f3tPdeyP0" :ret :addr :args ((ring :addr))
  "#ADVHzAQRzvI" :ret :i32 :args ()
  "#BKv16PL+en4" :ret :i32 :args ()
  "#DvsnlQr4yyk" :ret :i32 :args ()
  "#FcV33YZNrZY" :ret :i32 :args ()
  "#HRzaZ03MB4c" :ret :i32 :args ()
  "#Jd95if4IDsc" :ret :i32 :args ()
  "#KUQB9006te4" :ret :i32 :args ()
  "#KeUzwnv2znk" :ret :i32 :args ()
  "#LOAWrRdCsuI" :ret :i32 :args ()
  "#NLMqc049bmY" :ret :i32 :args ()
  "#Nir1S45p+k0" :ret :i32 :args ()
  "#OXsTjBOwUcs" :ret :i32 :args ()
  "#PLNywpi1zR4" :ret :i32 :args ()
  "#QGrI0Du9IYs" :ret :i32 :args ()
  "#RJGnXst7vUQ" :ret :i32 :args ()
  "#RbJwbKtBy48" :ret :i32 :args ()
  "#S+W03U2x0VU" :ret :i32 :args ()
  "#UK03t9UoOWU" :ret :i32 :args ()
  "#UnPujhtY1e4" :ret :i32 :args ()
  "#VG31URxchBE" :ret :i32 :args ()
  "#YpYvibqaqz0" :ret :i32 :args ()
  "#Zea6TpIIcuw" :ret :i32 :args ()
  "#cMDARlsd0IU" :ret :i32 :args ()
  "#cQlAR2dYW1U" :ret :i32 :args ()
  "#dLDAIKe6QPI" :ret :i32 :args ()
  "#l2XvCIV50-Q" :ret :i32 :args ()
  "#lbezsUkPojs" :ret :i32 :args ()
  "#mXntN6cqsj4" :ret :i32 :args ()
  "#n4spvEiudjI" :ret :i32 :args ()
  "#ngDRON91+-Y" :ret :i32 :args ()
  "#ozmQIEUnkNE" :ret :i32 :args ()
  "#p8H6QiaoXnY" :ret :i32 :args ()
  "#reqnnLJj9lo" :ret :i32 :args ()
  "#sAxJPDwmsBg" :ret :i32 :args ()
  "#sSI1ZHQh9as" :ret :i32 :args ()
  "#sYPAONMjsz4" :ret :i32 :args ()
  "#sn178+KL4FI" :ret :i32 :args ()
  "#vsxwtmT9mbY" :ret :i32 :args ()
  "#zzN06JMvPFc" :ret :i32 :args ()
  "sceAcmChain_Audio3dPO1_RenderObject" :ret :i32 :args ()
  "sceAcmGetTelemetry" :ret :i32 :args ()
  "sceAcm_ConvReverb_SharedInput_2" :ret :i32 :args ()
  "sceAcm_ConvReverb_SharedIr_2" :ret :i32 :args ())

(defhle-todo "libSceAppChecker"
  "sceAppCheckerAbort" :ret :i32 :args ()
  "sceAppCheckerExecute" :ret :i32 :args ()
  "sceAppCheckerExecuteEx" :ret :i32 :args ())

(defhle-todo "libSceAt9Enc"
  "sceAt9EncClearContext" :ret :i32 :args ((p-at9-enc-work-area :addr) (p-internal-result :addr))
  "sceAt9EncCreateEncoder" :ret :i32 :args ((p-at9-enc-work-area :addr) (p-at9-enc-param :addr) (mem-size :i32) (p-internal-result :addr))
  "sceAt9EncEncode" :ret :i32 :args ((p-at9-enc-work-area :addr) (p-input-buf :addr) (p-output-buf :addr) (input-buf-size :u32) (output-buf-size :u32) (p-output-data-byte :addr) (p-used-buf-size :addr) (p-internal-result :addr))
  "sceAt9EncFlush" :ret :i32 :args ((p-at9-enc-work-area :addr) (p-output-buf :addr) (output-buf-size :u32) (p-output-data-byte :addr) (p-internal-result :addr))
  "sceAt9EncQueryMemSize" :ret :i32 :args ((p-at9-enc-param :addr) (p-mem-size :addr) (p-internal-result :addr)))

(defhle-todo "libSceAudioLatencyEstimation"
  "sceAudioLatencyEstimationAddData" :ret :i32 :args ()
  "sceAudioLatencyEstimationGetDelayTime" :ret :i32 :args ()
  "sceAudioLatencyEstimationInitialize" :ret :i32 :args ()
  "sceAudioLatencyEstimationRelease" :ret :i32 :args ())

(defhle-todo "libSceAudiodec.native"
  "sceAudiodecClearContextEx" :ret :i32 :args ((context :addr) (handle :u32))
  "sceAudiodecCreateDecoderEx" :ret :i32 :args ((context :addr) (ctrl :addr) (codec-type :u32))
  "sceAudiodecDecode2" :ret :i32 :args ((handle :u32) (ctrl :addr))
  "sceAudiodecDecode2Ex" :ret :i32 :args ((context :addr) (handle :u32) (ctrl :addr))
  "sceAudiodecDecode2WithPriority" :ret :i32 :args ((handle :u32) (ctrl :addr) (priority :i32))
  "sceAudiodecDecode2WithPriorityEx" :ret :i32 :args ((context :addr) (handle :u32) (ctrl :addr) (priority :i32))
  "sceAudiodecDecodeEx" :ret :i32 :args ((context :addr) (handle :u32) (ctrl :addr))
  "sceAudiodecDecodeWithPriority" :ret :i32 :args ((handle :u32) (ctrl :addr) (priority :i32))
  "sceAudiodecDecodeWithPriorityEx" :ret :i32 :args ((context :addr) (handle :u32) (ctrl :addr) (priority :i32))
  "sceAudiodecDeleteDecoderEx" :ret :i32 :args ((context :addr) (handle :u32))
  "sceAudiodecGetAjmContext" :ret :i32 :args ((context :addr) (ajmi-context :addr) (ajm-context :addr))
  "sceAudiodecGetContext" :ret :i32 :args ((out :addr))
  "sceAudiodecInitialize" :ret :i32 :args ((context :addr))
  "sceAudiodecRegisterCodec" :ret :i32 :args ((context :addr) (codec-type :u32))
  "sceAudiodecTerminate" :ret :i32 :args ((context :addr))
  "sceAudiodecUnregisterCodec" :ret :i32 :args ((context :addr) (codec-type :u32)))

(defhle-todo "libSceAudiodecCpu"
  "sceAudiodecCpuClearContext" :ret :i32 :args ((memory :addr) (type :u32))
  "sceAudiodecCpuDecode" :ret :i32 :args ((ctrl :addr) (memory :addr) (type :u32))
  "sceAudiodecCpuInitDecoder" :ret :i32 :args ((ctrl :addr) (memory :addr) (type :u32))
  "sceAudiodecCpuInternalClearContext" :ret :i32 :args ((memory :addr) (type :u32))
  "sceAudiodecCpuInternalDecode" :ret :i32 :args ((ctrl :addr) (memory :addr) (type :u32))
  "sceAudiodecCpuInternalInitDecoder" :ret :i32 :args ((ctrl :addr) (memory :addr) (type :u32))
  "sceAudiodecCpuInternalQueryMemSize" :ret :i32 :args ((ctrl :addr) (memory :addr) (type :u32))
  "sceAudiodecCpuQueryMemSize" :ret :i32 :args ((ctrl :addr) (memory :addr) (type :u32)))

(defhle-todo "libSceAvPlayer.native"
  "sceAvPlayerPrintf" :ret :i32 :args ((format :addr)) :variadic 1
  "sceAvPlayerVprintf" :ret :i32 :args ((format :addr) (arguments :addr)))

(defhle-todo "libSceAvPlayerStreaming"
  "MvpHttpAbort" "MvpHttpDeInit" "MvpHttpGetLastError"
  "MvpHttpGet" "MvpHttpHeadCleanup" "MvpHttpHead"
  "MvpHttpInit" "MvpHttpPost" "MvpHttpSetCert"
  "MvpHttpSetRecvTimeout" "MvpHttpSetRedirectCb"
  "sceAvPlayerStreamingRegisterVprinf" :ret :i32 :args ((fn :addr))
  "sceTsCloseFile" :ret :i32 :args ((file :addr))
  "sceTsDisableRepresentation" :ret :i32 :args ((file :addr))
  "sceTsEnableRepresentation" :ret :i32 :args ((file :addr))
  "sceTsEnableStream" :ret :i32 :args ((file :addr))
  "sceTsGetAvailableBW" :ret :i32 :args ((file :addr) (bandwidth :addr))
  "sceTsGetLiveStatus" :ret :i32 :args ((file :addr) (status :addr))
  "sceTsGetNextAuInfo" :ret :i32 :args ((file :addr) (info :addr))
  "sceTsGetNextUnitData" :ret :i32 :args ((file :addr) (data :addr))
  "sceTsGetRepresentationCount" :ret :i32 :args ((file :addr))
  "sceTsGetRepresentationInfo" :ret :i32 :args ((ts :addr) (a2 :u32) (a3 :u32) (a4 :addr))
  "sceTsGetSeekWindow" :ret :i32 :args ((file :addr) (start :addr) (end :addr))
  "sceTsGetStreamInfo" :ret :i32 :args ((file :addr) (index :u32) (info :addr))
  "sceTsGetUrlEncryptionType" :ret :i32 :args ((file :addr))
  "sceTsJumpPTS" :ret :i32 :args ((file :addr))
  "sceTsOpenFile" :ret :i32 :args ()
  "sceTsOpenFileEx" :ret :i32 :args ()
  "sceTsReleaseBuffer" :ret :i32 :args ((ts :addr) (b :addr))
  "sceTsRepresentationIsEnabled" :ret :i32 :args ((ts :addr) (a2 :u32) (a3 :u32) (a4 :addr))
  "sceTsSetAvailableBW" :ret :i32 :args ((file :addr))
  "sceTsSetStartingBW" :ret :i32 :args ((file :addr))
  "sceTsStartFileStreaming" :ret :i32 :args ((file :addr) (first :addr) (second :addr))
  "sceTsStopFileStreaming" :ret :i32 :args ((file :addr)))

(defhle-todo "libSceBluetoothHid"
  "sceBluetoothHidDisconnectDevice" :ret :i32 :args ((device-id :i32))
  "sceBluetoothHidGetDeviceInfo" :ret :i32 :args ((device-id :i32) (info :addr))
  "sceBluetoothHidGetDeviceName" :ret :i32 :args ((device-handle :u64) (name-arg :addr))
  "sceBluetoothHidGetFeatureReport" :ret :i32 :args ((device-handle :u64) (report-id :u8))
  "sceBluetoothHidGetInputReport" :ret :i32 :args ((device-handle :u64) (report-id :u8))
  "sceBluetoothHidGetReportDescriptor" :ret :i32 :args ((device-handle :u64) (descriptor :addr) (size :usize))
  "sceBluetoothHidInterruptOutput" :ret :i32 :args ((device-handle :u64) (report-id :u8) (data :addr) (size :usize))
  "sceBluetoothHidSetFeatureReport" :ret :i32 :args ((device-handle :u64) (report-id :u8) (data :addr) (size :usize))
  "sceBluetoothHidSetOutputReport" :ret :i32 :args ((device-handle :u64) (report-id :u8) (data :addr) (size :usize)))

(defhle-todo "libSceCamera"
  "#AnqFx-nAxZM" :ret :i32 :args ()
  "#azeU8qML4VM" :ret :i32 :args ()
  "#kgRnfleNYNo" :ret :i32 :args ()
  "sceCamera2Close" :ret :i32 :args ((handle :i32))
  "sceCamera2Finalize" :ret :i32 :args ()
  "sceCamera2GetAttribute" :ret :i32 :args ((handle :i32))
  "sceCamera2GetAutoExposureGain" :ret :i32 :args ((handle :i32))
  "sceCamera2GetAutoWhiteBalance" :ret :i32 :args ((handle :i32))
  "sceCamera2GetCalibrationData" :ret :i32 :args ()
  "sceCamera2GetConfig" :ret :i32 :args ((handle :i32))
  "sceCamera2GetContrast" :ret :i32 :args ((handle :i32))
  "sceCamera2GetExposureGain" :ret :i32 :args ((handle :i32))
  "sceCamera2GetFieldOfView" :ret :i32 :args ((handle :i32))
  "sceCamera2GetFrameData" :ret :i32 :args ((handle :i32))
  "sceCamera2GetGamma" :ret :i32 :args ((handle :i32))
  "sceCamera2GetHue" :ret :i32 :args ((handle :i32))
  "sceCamera2GetSaturation" :ret :i32 :args ((handle :i32))
  "sceCamera2GetSharpness" :ret :i32 :args ((handle :i32))
  "sceCamera2GetWhiteBalance" :ret :i32 :args ((handle :i32))
  "sceCamera2Initialize" :ret :i32 :args ()
  "sceCamera2IsAttached" :ret :i32 :args ((device :i32))
  "sceCamera2IsValidFrameData" :ret :i32 :args ((handle :i32))
  "sceCamera2Open" :ret :i32 :args ((user-id :i32) (type :i32) (index :i32) (parameter :addr))
  "sceCamera2SetAttribute" :ret :i32 :args ((handle :i32))
  "sceCamera2SetAutoExposureGain" :ret :i32 :args ((handle :i32))
  "sceCamera2SetAutoWhiteBalance" :ret :i32 :args ((handle :i32))
  "sceCamera2SetConfig" :ret :i32 :args ((handle :i32))
  "sceCamera2SetContrast" :ret :i32 :args ((handle :i32))
  "sceCamera2SetExposureGain" :ret :i32 :args ((handle :i32))
  "sceCamera2SetGamma" :ret :i32 :args ((handle :i32))
  "sceCamera2SetHue" :ret :i32 :args ((handle :i32))
  "sceCamera2SetSaturation" :ret :i32 :args ((handle :i32))
  "sceCamera2SetSharpness" :ret :i32 :args ((handle :i32))
  "sceCamera2SetVideoSync" :ret :i32 :args ((handle :i32))
  "sceCamera2SetWhiteBalance" :ret :i32 :args ((handle :i32))
  "sceCamera2Start" :ret :i32 :args ((handle :i32))
  "sceCamera2Stop" :ret :i32 :args ((handle :i32))
  "sceCameraAccGetData" :ret :i32 :args ()
  "sceCameraAudioClose" :ret :i32 :args ()
  "sceCameraAudioGetData" :ret :i32 :args ((data :addr))
  "sceCameraAudioGetData2" :ret :i32 :args ((data :addr))
  "sceCameraAudioOpen" :ret :i32 :args ()
  "sceCameraAudioReset" :ret :i32 :args ()
  "sceCameraChangeAppModuleState" :ret :i32 :args ((app-module-id :i32))
  "sceCameraClose" :ret :i32 :args ((handle :i32))
  "sceCameraCloseByHandle" :ret :i32 :args ((handle :i32))
  "sceCameraDeviceOpen" :ret :i32 :args ()
  "sceCameraGetAttribute" :ret :i32 :args ((handle :i32) (attribute :addr))
  "sceCameraGetAutoExposureGain" :ret :i32 :args ((handle :i32) (channel :u32) (enable :addr) (option :addr))
  "sceCameraGetAutoWhiteBalance" :ret :i32 :args ((handle :i32) (channel :u32) (enable :addr) (option :addr))
  "sceCameraGetCalibData" :ret :i32 :args ()
  "sceCameraGetCalibDataForEve" :ret :i32 :args ((id :i32))
  "sceCameraGetCalibDataFromDevice" :ret :i32 :args ((id :i32) (calib-data :addr))
  "sceCameraGetCalibDataFromDeviceForEve" :ret :i32 :args ((id :i32))
  "sceCameraGetCalibrationData" :ret :i32 :args ((param :addr) (calibration-data :addr))
  "sceCameraGetConfig" :ret :i32 :args ((handle :i32) (config :addr))
  "sceCameraGetConnectedDeviceAndDriverMode" :ret :i32 :args ((info :addr))
  "sceCameraGetContrast" :ret :i32 :args ((handle :i32) (channel :u32) (contrast :addr) (option :addr))
  "sceCameraGetDefectivePixelCancellation" :ret :i32 :args ((handle :i32) (channel :u32) (enable :addr) (option :addr))
  "sceCameraGetDeviceConfig" :ret :i32 :args ((handle :i32) (config :addr))
  "sceCameraGetDeviceConfigWithoutHandle" :ret :i32 :args ((config :addr))
  "sceCameraGetDeviceID" :ret :i32 :args ()
  "sceCameraGetDeviceIDWithoutOpen" :ret :i32 :args ()
  "sceCameraGetDeviceInfo" :ret :i32 :args ((reserved :i32) (device-info :addr))
  "sceCameraGetExposureGain" :ret :i32 :args ((handle :i32) (channel :u32) (exposure-gain :addr) (option :addr))
  "sceCameraGetFrameData" :ret :i32 :args ((handle :i32) (frame-data :addr))
  "sceCameraGetGamma" :ret :i32 :args ((handle :i32) (channel :u32) (gamma :addr) (option :addr))
  "sceCameraGetHue" :ret :i32 :args ((handle :i32) (channel :u32) (hue :addr) (option :addr))
  "sceCameraGetLensCorrection" :ret :i32 :args ((handle :i32) (channel :u32) (enable :addr) (option :addr))
  "sceCameraGetMmapConnectedCount" :ret :i32 :args ((count :addr))
  "sceCameraGetProductInfo" :ret :i32 :args ((product-info :addr))
  "sceCameraGetRegister" :ret :i32 :args ()
  "sceCameraGetRegistryInfo" :ret :i32 :args ((registry-info :addr))
  "sceCameraGetSaturation" :ret :i32 :args ((handle :i32) (channel :u32) (saturation :addr) (option :addr))
  "sceCameraGetSharpness" :ret :i32 :args ((handle :i32) (channel :u32) (sharpness :addr) (option :addr))
  "sceCameraGetUsageInfo" :ret :i32 :args ()
  "sceCameraGetUsageInfoWithoutCountProcess" :ret :i32 :args ()
  "sceCameraGetVrCaptureInfo" :ret :i32 :args ()
  "sceCameraGetWhiteBalance" :ret :i32 :args ((handle :i32) (channel :u32) (white-balance :addr) (option :addr))
  "sceCameraInitializeRegistryCalibData" :ret :i32 :args ()
  "sceCameraIsAttached" :ret :i32 :args ((index :i32))
  "sceCameraIsConfigChangeDone" :ret :i32 :args ()
  "sceCameraIsConnectedForSystem" :ret :i32 :args ((handle :i32))
  "sceCameraIsValidFrameData" :ret :i32 :args ((handle :i32) (frame-data :addr))
  "sceCameraIsVrCaptureEnable" :ret :i32 :args ()
  "sceCameraOpen" :ret :i32 :args ((user-id :i32) (type :i32) (index :i32) (a3 :addr))
  "sceCameraOpenByModuleId" :ret :i32 :args ((user-id :i32) (type :i32) (index :i32) (param :addr) (app-module-id :i32))
  "sceCameraOpenByModuleIdWithMode" :ret :i32 :args ()
  "sceCameraRemoveAppModuleFocus" :ret :i32 :args ()
  "sceCameraSetAppModuleFocus" :ret :i32 :args ((app-module-id :i32) (buffer :addr))
  "sceCameraSetAttribute" :ret :i32 :args ((handle :i32) (attribute :addr))
  "sceCameraSetAttributeInternal" :ret :i32 :args ()
  "sceCameraSetAutoExposureGain" :ret :i32 :args ((handle :i32) (channel :u32) (a2 :u32) (option :addr))
  "sceCameraSetAutoWhiteBalance" :ret :i32 :args ((handle :i32) (channel :u32) (a2 :u32) (option :addr))
  "sceCameraSetCalibData" :ret :i32 :args ((id :i32) (calib-data :addr) (a2 :u64) (info :addr))
  "sceCameraSetCalibDataForEve" :ret :i32 :args ((id :i32) (calib-data :addr) (a2 :u64) (info :addr))
  "sceCameraSetConfig" :ret :i32 :args ((handle :i32) (config :addr))
  "sceCameraSetConfigInternal" :ret :i32 :args ((handle :i32) (config :addr))
  "sceCameraSetContrast" :ret :i32 :args ((handle :i32) (channel :u32) (a2 :u32) (option :addr))
  "sceCameraSetDebugStop" :ret :i32 :args ((stop :u32))
  "sceCameraSetDefectivePixelCancellation" :ret :i32 :args ((handle :i32) (channel :u32) (enable :u32) (option :addr))
  "sceCameraSetDefectivePixelCancellationInternal" :ret :i32 :args ((handle :i32) (channel :u32) (enable :u32) (option :addr))
  "sceCameraSetExposureGain" :ret :i32 :args ((handle :i32) (channel :u32) (exposure-gain :addr) (option :addr))
  "sceCameraSetForceActivate" :ret :i32 :args ((handle :i32))
  "sceCameraSetForceDriverMode" :ret :i32 :args ()
  "sceCameraSetGamma" :ret :i32 :args ((handle :i32) (channel :u32) (gamma :addr) (option :addr))
  "sceCameraSetHue" :ret :i32 :args ((handle :i32) (channel :u32) (a2 :i32) (option :addr))
  "sceCameraSetLensCorrection" :ret :i32 :args ((handle :i32) (channel :u32) (enable :u32) (option :addr))
  "sceCameraSetLensCorrectionInternal" :ret :i32 :args ((handle :i32) (channel :u32) (enable :u32) (option :addr))
  "sceCameraSetProcessFocus" :ret :i32 :args ((handle :i32) (buffer :addr))
  "sceCameraSetProcessFocusByHandle" :ret :i32 :args ((handle :i32))
  "sceCameraSetRegister" :ret :i32 :args ((device-id :u32) (address :u32) (data :addr) (size :i32))
  "sceCameraSetSaturation" :ret :i32 :args ((handle :i32) (channel :u32) (a2 :u32) (option :addr))
  "sceCameraSetSharpness" :ret :i32 :args ((handle :i32) (channel :u32) (sharpness :u32) (option :addr))
  "sceCameraSetTrackerMode" :ret :i32 :args ((mode :u32))
  "sceCameraSetUacModeInternal" :ret :i32 :args ()
  "sceCameraSetVideoSync" :ret :i32 :args ((handle :i32) (param :addr))
  "sceCameraSetVideoSyncInternal" :ret :i32 :args ((handle :i32) (param :addr))
  "sceCameraSetWhiteBalance" :ret :i32 :args ((handle :i32) (channel :u32) (white-balance :addr) (option :addr))
  "sceCameraStart" :ret :i32 :args ((handle :i32) (param :addr))
  "sceCameraStartByHandle" :ret :i32 :args ((handle :i32) (param :addr))
  "sceCameraStop" :ret :i32 :args ((handle :i32))
  "sceCameraStopByHandle" :ret :i32 :args ((handle :i32))
  "sceCameraWaitForEveReady" :ret :i32 :args ()
  "sceCameraWaitForLukeReady" :ret :i32 :args ())

(defhle-todo "libSceConnectAccountDialog"
  "sceConnectAccountDialogClose" :ret :i32 :args ()
  "sceConnectAccountDialogGetResult" :ret :i32 :args ((result :addr))
  "sceConnectAccountDialogGetStatus" :ret :i32 :args ()
  "sceConnectAccountDialogInitialize" :ret :i32 :args ()
  "sceConnectAccountDialogOpen" :ret :i32 :args ((param :addr))
  "sceConnectAccountDialogTerminate" :ret :i32 :args ()
  "sceConnectAccountDialogUpdateStatus" :ret :i32 :args ())

(defhle-todo "libSceContentDelete"
  "sceContentDeleteByIdListForSf" :ret :i32 :args ((content-ids :addr) (count :usize))
  "sceContentDeleteGlobalMstat" :ret :i32 :args ()
  "sceContentDeleteMemoryInitialize" :ret :i32 :args ()
  "sceContentDeleteMemoryTerminate" :ret :i32 :args ())

(defhle-todo "libSceContentExport"
  "sceContentExportAddToFavorites" :ret :i32 :args ((content-id :i64))
  "sceContentExportDataProvideFunction" :ret :i32 :args ()
  "sceContentExportFree" :ret :i32 :args ()
  "sceContentExportFrom" :ret :i32 :args ()
  "sceContentExportFromFileForSf" :ret :i32 :args ((exp-id :i32) (param :addr) (sf-param :addr) (source-path :addr) (thumbnail-path :addr) (path :addr) (path-buffer-length :usize))
  "sceContentExportFromFileWithContentIdList" :ret :i32 :args ((exp-id :i32) (param :addr) (source-path :addr) (thumbnail-path :addr) (content-ids :addr) (content-count :u32) (path :addr) (path-buffer-length :usize))
  "sceContentExportFromFileWithTitleIdList" :ret :i32 :args ((exp-id :i32) (param :addr) (source-path :addr) (thumbnail-path :addr) (title-id-list :addr) (path :addr) (path-buffer-length :usize))
  "sceContentExportInit" :ret :i32 :args ((param :addr))
  "sceContentExportMalloc" :ret :i32 :args ()
  "sceContentExportRemoveFromFavorites" :ret :i32 :args ((content-id :i64))
  "sceContentExportRenameContent" :ret :i32 :args ((content-id :i64) (name-arg :addr))
  "sceContentExportValidateContents" :ret :i32 :args ((content-ids :addr) (count :u32)))

(defhle-todo "libSceContentSearch"
  "#Np8cEpyDFRE" :ret :i32 :args ()
  "#X9e+hZfue0U" :ret :i32 :args ()
  "sceContentBinderEnd" :ret :i32 :args ()
  "sceContentBinderGetNumOfDifference" :ret :i32 :args ()
  "sceContentBinderInitialize" :ret :i32 :args ()
  "sceContentBinderIsUpdated" :ret :i32 :args ()
  "sceContentBinderReset" :ret :i32 :args ()
  "sceContentBinderSearchDifference" :ret :i32 :args ()
  "sceContentBinderStart" :ret :i32 :args ()
  "sceContentBinderTerminate" :ret :i32 :args ()
  "sceContentSearchAddAvContentCreatedEventCondition" :ret :i32 :args ((first :i32) (second :i32))
  "sceContentSearchDisableAvContentCreatedEvent" :ret :i32 :args ()
  "sceContentSearchEnableAvContentCreatedEvent" :ret :i32 :args ()
  "sceContentSearchGetApplicationLastUpdateId" :ret :i32 :args ((last-update-id :addr))
  "sceContentSearchGetContentIdByAvContentCreatedEvent" :ret :i32 :args ((event :addr) (content-id :addr))
  "sceContentSearchGetMyApplicationIndex" :ret :i32 :args ((index :addr))
  "sceContentSearchGetNumOfApplication" :ret :i32 :args ((column-set :addr) (column-set-length :u32) (order-by-conditions :addr) (order-by-conditions-length :u32) (num-of-application :addr) (last-update-id :addr))
  "sceContentSearchSearchApplication" :ret :i32 :args ((column-set :addr) (column-set-length :u32) (order-by-conditions :addr) (order-by-conditions-length :u32) (aggregated-conditions :addr) (aggregated-conditions-length :u32) (offset :u32) (limit :u32) (num-of-applications :addr) (infos :addr) (last-update-id :addr)))

(defhle-todo "libSceConvertKeycode"
  "sceConvertKeycodeGetCharacter" :ret :i32 :args ((keycode :u16) (state :u32) (type :u32) (character :addr))
  "sceConvertKeycodeGetCharacterFromKeyboardData" :ret :i32 :args ((key-data :addr) (index :i32) (state :u32) (keyboard-type :u32) (character :addr))
  "sceConvertKeycodeGetVirtualKeycode" :ret :i32 :args ((keycode :u16) (keyboard-type :u32) (virtual-keycode :addr)))

(defhle-todo "libSceDepth"
  "#unL9sWu4IIw" :ret :i32 :args ((handle :i32))
  "_sceDepthCalcHeteroAdjustParam" :ret :i32 :args ()
  "_sceDepthHeadCandidateTrackerGetInformation" :ret :i32 :args ()
  "_sceDepthHeadCandidateTrackerSetInformation" :ret :i32 :args ()
  "_sceDepthSetCameraFactoryCalibrationData" :ret :i32 :args ((handle :i32))
  "_sceDepthSetHeteroAdjustParam" :ret :i32 :args ((handle :i32))
  "_sceDepthSetHeteroMode" :ret :i32 :args ((handle :i32))
  "sceDepthCalculateRectificationInformation" :ret :i32 :args ()
  "sceDepthDisableHeteroMode" :ret :i32 :args ((handle :i32))
  "sceDepthEnableExtendedMode" :ret :i32 :args ()
  "sceDepthEnableHeteroMode" :ret :i32 :args ((handle :i32))
  "sceDepthEnableHeteroModeAndGenerateInformation" :ret :i32 :args ((handle :i32))
  "sceDepthGetCalibrationData" :ret :i32 :args ()
  "sceDepthGetImage" :ret :i32 :args ()
  "sceDepthGetRectificationInformation" :ret :i32 :args ()
  "sceDepthGetSrParameter" :ret :i32 :args ((handle :i32))
  "sceDepthHandCandidateTrackerGetResult" :ret :i32 :args ()
  "sceDepthHasCalibrationData" :ret :i32 :args ((handle :i32))
  "sceDepthHeadCandidateDetectorGetResults" :ret :i32 :args ((handle :i32))
  "sceDepthHeadCandidateTrackerGetResult" :ret :i32 :args ()
  "sceDepthHeadCandidateTrackerSetValidationInformation" :ret :i32 :args ()
  "sceDepthInitialize" :ret :i32 :args ()
  "sceDepthLoadCalibrationData" :ret :i32 :args ((handle :i32))
  "sceDepthQueryMemory" :ret :i32 :args ()
  "sceDepthSaveInternalBuffers" :ret :i32 :args ((handle :i32))
  "sceDepthSetCalibrationData" :ret :i32 :args ()
  "sceDepthSetCommands" :ret :i32 :args ()
  "sceDepthSetPostFilterParameter" :ret :i32 :args ((handle :i32))
  "sceDepthSetPreFilterParameter" :ret :i32 :args ((handle :i32))
  "sceDepthSetRectificationInformation" :ret :i32 :args ()
  "sceDepthSetRoi" :ret :i32 :args ()
  "sceDepthSetRoiset" :ret :i32 :args ()
  "sceDepthSetSrParameter" :ret :i32 :args ((handle :i32))
  "sceDepthSetSrTnrParameter" :ret :i32 :args ((handle :i32))
  "sceDepthSubmit" :ret :i32 :args ((handle :i32))
  "sceDepthTerminate" :ret :i32 :args ((handle :i32))
  "sceDepthUpdate" :ret :i32 :args ()
  "sceDepthValidateCurrentCalibrationData" :ret :i32 :args ()
  "sceDepthWaitAndExecutePostProcess" :ret :i32 :args ((handle :i32)))

(defhle-todo "libSceDepth2"
  "#tLM3AwtzaHs" :ret :i32 :args ((handle :i32) (data :addr) (count :i32))
  "sceDepth2GetImage" :ret :i32 :args ((handle :i32) (argument1 :u32) (image :addr) (argument3 :u32))
  "sceDepth2Initialize" :ret :i32 :args ()
  "sceDepth2QueryMemory" :ret :i32 :args ((param :addr) (mem :addr))
  "sceDepth2SaveInternalBuffers" :ret :i32 :args ((handle :i32))
  "sceDepth2SetCameraFactoryCalibrationData" :ret :i32 :args ((handle :i32))
  "sceDepth2SetCommand" :ret :i32 :args ()
  "sceDepth2SetRoi" :ret :i32 :args ()
  "sceDepth2Submit" :ret :i32 :args ((handle :i32))
  "sceDepth2Terminate" :ret :i32 :args ()
  "sceDepth2WaitAndExecutePostProcess" :ret :i32 :args ((handle :i32)))

(defhle-todo "libSceDiscId"
  "sceDiscIdGet" :ret :i32 :args ((disc-id :addr))
  "sceDiscIdGet2" :ret :i32 :args ((disc-id :addr) (flags :u32)))

(defhle-todo "libSceDiscMap"
  "#5+vOlukvkfg" :ret :i32 :args ()
  "#fJgP+wqifno" :ret :i32 :args ((path :addr) (offset :i64) (size :i64) (location :addr) (lba :addr) (lba-count :addr))
  "#ioKMruft1ek" :ret :i32 :args ((path :addr) (offset :i64) (size :i64) (flags :addr) (out1 :addr) (out2 :addr))
  "sceDiscMapUnknown_fJgP_plus_wqifno" "sceDiscMapUnknown_ioKMruft1ek")

(defhle-todo "libSceDtsEnc"
  "sceDtsEncCreateEncoder" :ret :i32 :args ((handle :addr) (param :addr) (status :addr))
  "sceDtsEncDeleteEncoder" :ret :i32 :args ()
  "sceDtsEncEncode" :ret :i32 :args ()
  "sceDtsEncEncodeAsync" :ret :i32 :args ()
  "sceDtsEncFlush" :ret :i32 :args ()
  "sceDtsEncIsEncoding" :ret :i32 :args ()
  "sceDtsEncWaitEncode" :ret :i32 :args ())

(defhle-todo "libSceEditMp4"
  "sceEditMp4Abort" :ret :i32 :args ((handle :addr))
  "sceEditMp4Edit" :ret :i32 :args ((handle :addr) (argument2 :addr) (argument3 :addr) (argument4 :addr))
  "sceEditMp4GetStatus" :ret :i32 :args ((handle :addr) (status :addr))
  "sceEditMp4Initialize" :ret :i32 :args ((param :addr) (handle :addr))
  "sceEditMp4InitializeParam" :ret :void :args ((param :addr))
  "sceEditMp4QueryMemSize" :ret :u64 :args ()
  "sceEditMp4SetFinishCallback" :ret :i32 :args ((handle :addr))
  "sceEditMp4Terminate" :ret :i32 :args ((handle :addr))
  "sceEditMp4Unite" :ret :i32 :args ((handle :addr) (argument2 :addr) (argument3 :addr) (argument4 :addr)))

(defhle-todo "libSceErrorDialog"
  "sceErrorDialogOpenDetail" :ret :i32 :args ()
  "sceErrorDialogOpenWithReport" :ret :i32 :args ())

(defhle-todo "libSceFace"
  "sceFaceAgeGetWorkingMemorySize" :ret :i32 :args ()
  "sceFaceAgeRangeEstimate" :ret :i32 :args ()
  "sceFaceAgeRangeIntegrate" :ret :i32 :args ()
  "sceFaceAllParts" :ret :i32 :args ()
  "sceFaceAllPartsGetWorkingMemorySize" :ret :i32 :args ()
  "sceFaceAttribute" :ret :i32 :args ()
  "sceFaceAttributeGetWorkingMemorySize" :ret :i32 :args ()
  "sceFaceDetection" :ret :i32 :args ()
  "sceFaceDetectionEx" :ret :i32 :args ()
  "sceFaceDetectionGetDefaultParam" :ret :i32 :args ((param :addr))
  "sceFaceDetectionGetWorkingMemorySize" :ret :i32 :args ()
  "sceFaceDetectionLocal" :ret :i32 :args ()
  "sceFaceEstimatePoseRegion" :ret :i32 :args ()
  "sceFaceIdentifyExGetFeature" :ret :i32 :args ()
  "sceFaceIdentifyExGetWorkingMemorySize" :ret :i32 :args ()
  "sceFaceIdentifyExSimilarity" :ret :i32 :args ()
  "sceFaceIdentifyGetFeature" :ret :i32 :args ()
  "sceFaceIdentifyGetWorkingMemorySize" :ret :i32 :args ()
  "sceFaceIdentifyLiteGetFeature" :ret :i32 :args ()
  "sceFaceIdentifyLiteGetWorkingMemorySize" :ret :i32 :args ()
  "sceFaceIdentifyLiteSimilarity" :ret :i32 :args ()
  "sceFaceIdentifySimilarity" :ret :i32 :args ()
  "sceFaceParts" :ret :i32 :args ()
  "sceFacePartsEx" :ret :i32 :args ()
  "sceFacePartsGetWorkingMemorySize" :ret :i32 :args ()
  "sceFacePartsResultCheck" :ret :i32 :args ()
  "sceFaceShapeFit" :ret :i32 :args ()
  "sceFaceShapeGetWorkingMemorySize" :ret :i32 :args ()
  "sceFaceShapeTrack" :ret :i32 :args ())

(defhle-todo "libSceFaceTracker"
  "sceFaceTrackerAddUserFeature" :ret :i32 :args ()
  "sceFaceTrackerFinalize" :ret :i32 :args ()
  "sceFaceTrackerGetDefaultConfig" :ret :i32 :args ((config :addr))
  "sceFaceTrackerGetResult" :ret :i32 :args ()
  "sceFaceTrackerGetTrackIdByUserId" :ret :i32 :args ((user-id :i32) (context :addr))
  "sceFaceTrackerGetUserFeature" :ret :i32 :args ((user-id :i32) (feature :addr) (feature-size :addr) (context :addr))
  "sceFaceTrackerGetUserIdByTrackId" :ret :i32 :args ((track-id :i32) (context :addr))
  "sceFaceTrackerGetWorkingMemorySize" :ret :i32 :args ()
  "sceFaceTrackerInitialize" :ret :i32 :args ()
  "sceFaceTrackerRegisterFixUserIdCallback" :ret :i32 :args ((callback :addr) (user-arg :addr) (context :addr))
  "sceFaceTrackerRegisterLostTargetCallback" :ret :i32 :args ((callback :addr) (user-arg :addr) (context :addr))
  "sceFaceTrackerRegisterRecoveryFromLostTargetCallback" :ret :i32 :args ((callback :addr) (user-arg :addr) (context :addr))
  "sceFaceTrackerRegisterStartTrackingCallback" :ret :i32 :args ((callback :addr) (user-arg :addr) (context :addr))
  "sceFaceTrackerRegisterStopTrackingCallback" :ret :i32 :args ((callback :addr) (user-arg :addr) (context :addr))
  "sceFaceTrackerRegisterUser" :ret :i32 :args ((user-id :i32) (feature :addr) (feature-size :i32) (context :addr))
  "sceFaceTrackerReset" :ret :i32 :args ()
  "sceFaceTrackerSearchTarget" :ret :i32 :args ()
  "sceFaceTrackerStartTracking" :ret :i32 :args ()
  "sceFaceTrackerStopTracking" :ret :i32 :args ()
  "sceFaceTrackerUnregisterUser" :ret :i32 :args ((user-id :i32) (context :addr))
  "sceFaceTrackerUpdate" :ret :i32 :args ())

(defhle-todo "libSceFios2"
  "sceFiosArchiveGetDecompressorThreadCount" :ret :i32 :args ()
  "sceFiosArchiveGetMountBufferSize" :ret :i32 :args ((attr :addr) (path :addr) (out-size :addr))
  "sceFiosArchiveGetMountBufferSizeSync" :ret :i64 :args ((attr :addr) (path :addr) (out-size :addr))
  "sceFiosArchiveMount" :ret :i32 :args ((attr :addr) (out-archive :addr) (archive-path :addr) (mount-path :addr) (buffer :addr) (buffer-size :u64) (mount-params :addr))
  "sceFiosArchiveMountSync" :ret :i32 :args ((attr :addr) (out-archive :addr) (archive-path :addr) (mount-path :addr) (buffer :addr) (buffer-size :u64) (mount-params :addr))
  "sceFiosArchiveMountWithOrder" :ret :i32 :args ((attr :addr) (out-archive :addr) (archive-path :addr) (mount-path :addr) (buffer :addr) (buffer-size :u64) (mount-params :addr) (order :u32))
  "sceFiosArchiveMountWithOrderSync" :ret :i32 :args ((attr :addr) (out-archive :addr) (archive-path :addr) (mount-path :addr) (buffer :addr) (buffer-size :u64) (mount-params :addr) (order :u32))
  "sceFiosArchiveSetDecompressorThreadCount" :ret :i32 :args ((count :u8))
  "sceFiosArchiveUnmount" :ret :i32 :args ((attr :addr) (archive :i32))
  "sceFiosArchiveUnmountSync" :ret :i32 :args ((attr :addr) (archive :i32))
  "sceFiosCacheContainsFileSync" :ret :i64 :args ((path :addr) (out-cached :addr))
  "sceFiosClearTimeStamps" :ret :void :args ()
  "sceFiosDebugDumpDH" :ret :addr :args ((handle :i32) (buffer :addr) (size :usize))
  "sceFiosDebugDumpDate" :ret :addr :args ((date :u64) (buffer :addr) (size :usize))
  "sceFiosDebugDumpError" :ret :addr :args ((error :i32) (buffer :addr) (size :usize))
  "sceFiosDebugDumpFH" :ret :addr :args ((handle :i32) (buffer :addr) (size :usize))
  "sceFiosDebugDumpOp" :ret :addr :args ((op :i32) (buffer :addr) (size :usize))
  "sceFiosIOFilterAdd" :ret :i32 :args ((index :i32) (callback :addr) (context :addr))
  "sceFiosIOFilterCache" :ret :i32 :args ((config :addr) (index :i32) (context :addr))
  "sceFiosIOFilterGetInfo" :ret :i32 :args ((index :i32) (callback :addr) (context :addr))
  "sceFiosIOFilterPsarcDearchiver" :ret :i32 :args ((descriptor :addr) (mode :i32) (context :addr))
  "sceFiosIOFilterRemove" :ret :i32 :args ((index :i32))
  "sceFiosOverlayAdd" :ret :i32 :args ((overlay :addr) (context :addr))
  "sceFiosOverlayGetInfo" :ret :i32 :args ((id :i32) (out-info :addr))
  "sceFiosOverlayGetList" :ret :i32 :args ((ids :addr) (capacity :u64) (count :addr))
  "sceFiosOverlayModify" :ret :i32 :args ((id :i32) (overlay :addr))
  "sceFiosOverlayRemove" :ret :i32 :args ((id :i32))
  "sceFiosOverlayResolveSync" :ret :i32 :args ((flag :i32) (path :addr) (result :addr) (capacity :usize))
  "sceFiosPrintTimeStamps" :ret :i64 :args ()
  "sceFiosPrintf" :ret :i32 :args ((format :addr)) :variadic 1
  "sceFiosResolve" :ret :i32 :args ((attr :addr) (request :addr) (result :addr))
  "sceFiosResolveSync" :ret :i32 :args ((attr :addr) (request :addr) (result :addr))
  "sceFiosSaveTimeStamp" :ret :i64 :args ((tag :addr) (value :i32))
  "sceFiosTraceTimestamp" :ret :i64 :args ((buffer :addr) (size :u64))
  "sceFiosVprintf" :ret :i32 :args ((format :addr) (args :addr)))

(defhle-todo "libSceFont"
  "FillBackendDispatch"
  "sceFontClearDeviceCache" :ret :i32 :args ((library :addr))
  "sceFontControl" :ret :i32 :args ((command :i32) (object :addr) (argument :u64))
  "sceFontCreateGraphicsDevice" :ret :i32 :args ((memory :addr) (param :addr) (device :addr))
  "sceFontCreateGraphicsService" :ret :i32 :args ((memory :addr) (param :addr) (service :addr))
  "sceFontCreateGraphicsServiceWithEdition" :ret :i32 :args ((memory :addr) (param :addr) (unused-slot :u64) (service :addr))
  "sceFontCreateWords" :ret :i32 :args ((memory :addr) (source :addr) (unused-slot :u64) (words :addr))
  "sceFontDestroyGraphicsDevice" :ret :i32 :args ((device :addr))
  "sceFontDestroyGraphicsService" :ret :i32 :args ((service :addr))
  "sceFontDestroyWords" :ret :i32 :args ((words :addr))
  "sceFontDettachDeviceCacheBuffer" :ret :i32 :args ((library :addr) (buffer :addr) (size :addr))
  "sceFontGetAttribute" :ret :i32 :args ((font-handle :addr) (attribute :i32) (now-attribute :addr))
  "sceFontGetCharGlyphCode" :ret :i32 :args ((font-handle :addr) (code :u32) (glyph-code :addr))
  "sceFontGetCharVariationGlyphCode" :ret :i32 :args ()
  "sceFontGetEffectSlant" :ret :i32 :args ((font-handle :addr) (slant-ratio :addr))
  "sceFontGetEffectWeight" :ret :i32 :args ((font-handle :addr) (weight-xscale :addr) (weight-yscale :addr) (mode :addr))
  "sceFontGetFontGlyphsCount" :ret :i32 :args ((font-handle :addr) (glyphs-count :addr))
  "sceFontGetFontGlyphsOutlineProfile" :ret :i32 :args ((font :addr) (profile :addr))
  "sceFontGetFontMetrics" :ret :i32 :args ((font :addr) (mode :u32) (metrics :addr))
  "sceFontGetFontResolution" :ret :i32 :args ((font-handle :addr) (p-resolution :addr) (p-scale-pixel :addr))
  "sceFontGetFontStyleInformation" :ret :i32 :args ((font :addr) (information :addr))
  "sceFontGetGlyphExpandBufferState" :ret :i32 :args ((font :addr) (state :addr))
  "sceFontGetLibrary" :ret :i32 :args ((font-handle :addr) (p-library :addr))
  "sceFontGetPixelResolution" :ret :i32 :args ((library :addr) (sub-pixel-count :addr))
  "sceFontGetRenderEffectSlant" :ret :i32 :args ((font-handle :addr) (slant-ratio :addr))
  "sceFontGetRenderEffectWeight" :ret :i32 :args ((font-handle :addr) (weight-xscale :addr) (weight-yscale :addr) (mode :addr))
  "sceFontGetRenderScalePixel" :ret :i32 :args ((font-handle :addr) (w :addr) (h :addr))
  "sceFontGetRenderScalePoint" :ret :i32 :args ((font-handle :addr) (w :addr) (h :addr))
  "sceFontGetRenderScaledKerning" :ret :i32 :args ((font-handle :addr) (pre-code :u32) (code :u32) (kerning :addr))
  "sceFontGetResolutionDpi" :ret :i32 :args ((font-handle :addr) (h-dpi :addr) (v-dpi :addr))
  "sceFontGetScalePixel" :ret :i32 :args ((font-handle :addr) (w :addr) (h :addr))
  "sceFontGetScalePoint" :ret :i32 :args ((font-handle :addr) (w :addr) (h :addr))
  "sceFontGetScriptLanguage" :ret :i32 :args ((font-handle :addr) (font-script :i32) (font-language :addr))
  "sceFontGetTypographicDesign" :ret :i32 :args ((font-handle :addr) (typographic :i32) (feature :addr))
  "sceFontGlyphGetAttribute" :ret :i32 :args ((glyph :addr) (attribute :i32) (now-attribute :addr))
  "sceFontGlyphGetGlyphForm" :ret :i32 :args ((glyph :addr))
  "sceFontGlyphGetMetricsForm" :ret :i32 :args ((glyph :addr))
  "sceFontGlyphGetOutlineVertexes" :ret :i32 :args ()
  "sceFontGlyphGetScalePixel" :ret :i32 :args ((glyph :addr) (w :addr) (h :addr))
  "sceFontGlyphRefersMetrics" :ret :addr :args ((glyph :addr))
  "sceFontGlyphRefersMetricsHorizontal" :ret :addr :args ((glyph :addr))
  "sceFontGlyphRefersMetricsHorizontalAdvance" :ret :addr :args ((glyph :addr))
  "sceFontGlyphRefersMetricsHorizontalX" :ret :addr :args ((glyph :addr))
  "sceFontGlyphRenderImage" :ret :i32 :args ((glyph :addr) (style-frame :addr) (renderer :addr) (surface :addr) (x :f32) (y :f32) (metrics :addr) (output :addr))
  "sceFontGlyphRenderImageHorizontal" :ret :i32 :args ((glyph :addr) (style-frame :addr) (renderer :addr) (surface :addr) (x :f32) (y :f32) (metrics :addr) (output :addr))
  "sceFontGlyphRenderImageVertical" :ret :i32 :args ((glyph :addr) (style-frame :addr) (renderer :addr) (surface :addr) (x :f32) (y :f32) (metrics :addr) (output :addr))
  "sceFontGraphicsAdjustFillRadialGradient" :ret :i32 :args ()
  "sceFontGraphicsAdjustGradientSpread" :ret :i32 :args ()
  "sceFontGraphicsAppendGradientSegment" :ret :i32 :args ((graphics-object :addr) (gradient :addr) (position :f32) (color :addr))
  "sceFontGraphicsBeginFrame" :ret :i32 :args ((frame :addr) (flags :u64) (resource :addr))
  "sceFontGraphicsCanvasClearPreprocess" :ret :i32 :args ()
  "sceFontGraphicsCanvasGetPreprocess" :ret :i32 :args ()
  "sceFontGraphicsCanvasRenewal" :ret :i32 :args ()
  "sceFontGraphicsCanvasSetSurfaceFill" :ret :i32 :args ()
  "sceFontGraphicsCanvasSetSurfaceFillWithLayout" :ret :i32 :args ()
  "sceFontGraphicsCanvasSetSurfaceFillWithMapping" :ret :i32 :args ()
  "sceFontGraphicsCanvasStartDrawing" :ret :i32 :args ()
  "sceFontGraphicsDefineIndexedVertexesGlyph" :ret :i32 :args ()
  "sceFontGraphicsDesignStartDrawing" :ret :i32 :args ()
  "sceFontGraphicsDrawRectangleShape" :ret :i32 :args ()
  "sceFontGraphicsDrawRegionShape" :ret :i32 :args ()
  "sceFontGraphicsDrawVertexesGlyph" :ret :i32 :args ()
  "sceFontGraphicsDrawingCancel" :ret :i32 :args ((frame :addr))
  "sceFontGraphicsDrawingFinish" :ret :i32 :args ((frame :addr) (device :addr))
  "sceFontGraphicsDrawupFillFlatColor" :ret :i32 :args ((graphics-object :addr) (color :addr) (output :addr))
  "sceFontGraphicsDrawupFillLinearGradient" :ret :i32 :args ((graphics-object :addr) (mode :u32) (color1 :addr) (color2 :addr) (output :addr) (extent0 :f32) (extent1 :f32) (x0 :f32) (y0 :f32) (x1 :f32) (y1 :f32))
  "sceFontGraphicsDrawupFillRadialGradient" :ret :i32 :args ((graphics-object :addr) (mode :u32) (color1 :addr) (color2 :addr) (output :addr) (extent0 :f32) (extent1 :f32) (x0 :f32) (y0 :f32) (x1 :f32) (y1 :f32))
  "sceFontGraphicsDrawupFillTextureImageObject" :ret :i32 :args ((graphics-object :addr) (fill-object :addr) (mode :u32) (output :addr) (x :f32) (y :f32) (width :f32) (height :f32))
  "sceFontGraphicsDrawupFillTexturePatternObject" :ret :i32 :args ((graphics-object :addr) (fill-object :addr) (mode :u32) (format :u32) (select :u32) (dimension1 :u32) (option1 :u32) (option2 :u32) (dimension2 :u32) (output :addr))
  "sceFontGraphicsEndFrame" :ret :i32 :args ((frame :addr))
  "sceFontGraphicsExchangeResource" :ret :i32 :args ((resource :addr) (replacement :addr) (previous :addr))
  "sceFontGraphicsFillMethodInit" :ret :i32 :args ((method :addr) (mode :i32) (type :i32))
  "sceFontGraphicsFillPlotInit" :ret :i32 :args ((plot :addr) (region :addr))
  "sceFontGraphicsFillPlotSetLayout" :ret :i32 :args ((plot :addr) (first :i32) (second :i32))
  "sceFontGraphicsFillPlotSetMapping" :ret :i32 :args ((plot :addr) (first :f32) (second :f32) (third :f32) (fourth :f32))
  "sceFontGraphicsFillRatesInit" :ret :i32 :args ((rates :addr) (fill :addr) (effect :u32))
  "sceFontGraphicsFillRatesSetFillEffect" :ret :i32 :args ((rates :addr) (fill :addr) (effect :u32))
  "sceFontGraphicsFillRatesSetLayout" :ret :i32 :args ((rates :addr) (first :i32) (second :i32))
  "sceFontGraphicsFillRatesSetMapping" :ret :i32 :args ((rates :addr) (first :f32) (second :f32) (third :f32) (fourth :f32))
  "sceFontGraphicsFindIndexedVertexesGlyph" :ret :i32 :args ()
  "sceFontGraphicsGetDeviceUsage" :ret :i32 :args ((device :addr) (usage :addr))
  "sceFontGraphicsGetDrawingFrameHandle" :ret :i32 :args ()
  "sceFontGraphicsGetIndexedVertexesGlyph" :ret :i32 :args ()
  "sceFontGraphicsGetVertexesGlyphMetrics" :ret :i32 :args ()
  "sceFontGraphicsGetVertexesGlyphScale" :ret :i32 :args ()
  "sceFontGraphicsProcessRenderSequence" :ret :i32 :args ()
  "sceFontGraphicsProcessSetSyncPolicy" :ret :i32 :args ()
  "sceFontGraphicsProcessWaitAllSequences" :ret :i32 :args ()
  "sceFontGraphicsProcessWaitSequence" :ret :i32 :args ()
  "sceFontGraphicsRegionInit" :ret :i32 :args ((region :addr) (x :f32) (y :f32) (width :f32) (height :f32))
  "sceFontGraphicsRegionInitCircular" :ret :i32 :args ((region :addr) (center-x :f32) (center-y :f32) (outer-radius :f32) (inner-radius :f32))
  "sceFontGraphicsRegionInitRoundish" :ret :i32 :args ((region :addr) (x :f32) (y :f32) (width :f32) (height :f32) (outer-radius :f32) (inner-radius :f32) (flags :u32))
  "sceFontGraphicsRelease" :ret :i32 :args ((object :addr))
  "sceFontGraphicsRenderResource" :ret :i32 :args ((frame :addr) (design :addr) (x :f32) (y :f32) (resource :addr))
  "sceFontGraphicsReportError" :ret :i32 :args ((error :i32))
  "sceFontGraphicsSetFramePolicy" :ret :i32 :args ((resource :addr) (policy :i32) (value :u32))
  "sceFontGraphicsSetVertexesGlyphScale" :ret :i32 :args ()
  "sceFontGraphicsSetupClipping" :ret :i32 :args ((resource :addr) (region :addr))
  "sceFontGraphicsSetupColorRates" :ret :i32 :args ((resource :addr) (red :f32) (green :f32) (blue :f32) (alpha :f32))
  "sceFontGraphicsSetupFillMethod" :ret :i32 :args ((resource :addr) (method :addr))
  "sceFontGraphicsSetupFillRates" :ret :i32 :args ((resource :addr) (rates :addr))
  "sceFontGraphicsSetupGlyphFill" :ret :i32 :args ((resource :addr) (fill :addr))
  "sceFontGraphicsSetupGlyphFillPlot" :ret :i32 :args ((resource :addr) (plot :addr))
  "sceFontGraphicsSetupHandleDefault" :ret :i32 :args ((resource :addr) (flags :u64))
  "sceFontGraphicsSetupLocation" :ret :i32 :args ((resource :addr) (x :f32) (y :f32))
  "sceFontGraphicsSetupPositioning" :ret :i32 :args ((resource :addr) (flags :u32) (x :f32) (y :f32))
  "sceFontGraphicsSetupRotation" :ret :i32 :args ((resource :addr) (angle :f32) (pivot-x :f32) (pivot-y :f32))
  "sceFontGraphicsSetupScaling" :ret :i32 :args ((resource :addr) (scale-x :f32) (scale-y :f32) (pivot-x :f32) (pivot-y :f32))
  "sceFontGraphicsSetupShapeFill" :ret :i32 :args ((resource :addr) (fill :addr))
  "sceFontGraphicsSetupShapeFillPlot" :ret :i32 :args ((resource :addr) (plot :addr))
  "sceFontGraphicsSetupSlantShift" :ret :i32 :args ()
  "sceFontGraphicsStructureCanvas" :ret :i32 :args ((device :addr) (width :u32) (height :u32) (format :i32) (canvas :addr))
  "sceFontGraphicsStructureCanvasSequence" :ret :i32 :args ((device :addr) (canvas :addr) (surface :addr) (flags :u64) (sequence :addr))
  "sceFontGraphicsStructureDesign" :ret :i32 :args ((device :addr) (format :i32) (design :addr))
  "sceFontGraphicsStructureDesignResource" :ret :i32 :args ((device :addr) (design :addr) (resource :addr))
  "sceFontGraphicsStructureSurfaceTexture" :ret :i32 :args ((device :addr) (surface :addr) (texture :addr))
  "sceFontGraphicsStructureVertexesGlyph" :ret :i32 :args ()
  "sceFontGraphicsSurfaceSetTargetView" :ret :i32 :args ()
  "sceFontGraphicsTextureGetSurface" :ret :i32 :args ()
  "sceFontGraphicsTextureMakeFillTexture" :ret :i32 :args ()
  "sceFontGraphicsTextureMakeFillTextureImage" :ret :i32 :args ()
  "sceFontGraphicsTextureRefersSurface" :ret :addr :args ((texture :addr))
  "sceFontGraphicsUndefineIndexedVertexesGlyph" :ret :i32 :args ()
  "sceFontGraphicsUndefineIndexedVertexesGlyphAll" :ret :i32 :args ()
  "sceFontGraphicsUndefineIndexedVertexesGlyphs" :ret :i32 :args ()
  "sceFontGraphicsUpdateClipping" :ret :i32 :args ((resource :addr) (region :addr))
  "sceFontGraphicsUpdateColorRates" :ret :i32 :args ((resource :addr) (red :f32) (green :f32) (blue :f32) (alpha :f32))
  "sceFontGraphicsUpdateFillMethod" :ret :i32 :args ((resource :addr) (method :addr))
  "sceFontGraphicsUpdateFillRates" :ret :i32 :args ((resource :addr) (rates :addr))
  "sceFontGraphicsUpdateGlyphFill" :ret :i32 :args ((resource :addr) (fill :addr))
  "sceFontGraphicsUpdateGlyphFillPlot" :ret :i32 :args ((resource :addr) (plot :addr))
  "sceFontGraphicsUpdateLocation" :ret :i32 :args ((resource :addr) (x :f32) (y :f32))
  "sceFontGraphicsUpdatePositioning" :ret :i32 :args ((resource :addr) (flags :u32) (x :f32) (y :f32))
  "sceFontGraphicsUpdateRotation" :ret :i32 :args ((resource :addr) (angle :f32) (pivot-x :f32) (pivot-y :f32))
  "sceFontGraphicsUpdateScaling" :ret :i32 :args ((resource :addr) (scale-x :f32) (scale-y :f32) (pivot-x :f32) (pivot-y :f32))
  "sceFontGraphicsUpdateShapeFill" :ret :i32 :args ((resource :addr) (fill :addr))
  "sceFontGraphicsUpdateShapeFillPlot" :ret :i32 :args ((resource :addr) (plot :addr))
  "sceFontGraphicsUpdateSlantShift" :ret :i32 :args ()
  "sceFontOpenFontFile" :ret :i32 :args ((library :addr) (path :addr) (open-mode :u32) (open-detail :addr) (p-font-handle :addr))
  "sceFontOutlineVertexesInterfaceInit" :ret :i32 :args ((interface :addr) (first :addr) (second :addr) (count :u64))
  "sceFontRenderSurfaceSetStyleFrame" :ret :i32 :args ((render-surface :addr) (style-frame :addr))
  "sceFontRendererGetOutlineBufferSize" :ret :i32 :args ((font-renderer :addr) (size :addr))
  "sceFontRendererResetOutlineBuffer" :ret :i32 :args ((font-renderer :addr))
  "sceFontRendererSetOutlineBufferPolicy" :ret :i32 :args ((font-renderer :addr) (buffer-policy :u64) (basal-size :u32) (limit-size :u32))
  "sceFontSetFontsOpenMode" :ret :i32 :args ((library :addr) (open-mode :u32))
  "sceFontSetGraphicsErrorCallback" :ret :void :args ((callback :addr))
  "sceFontSetResolutionDpi" :ret :i32 :args ((font-handle :addr) (h-dpi :u32) (v-dpi :u32))
  "sceFontSetScalePoint" :ret :i32 :args ((font-handle :addr) (w :f32) (h :f32))
  "sceFontSetScriptLanguage" :ret :i32 :args ((font-handle :addr) (font-script :i32) (font-language :i32))
  "sceFontSetTypographicDesign" :ret :i32 :args ((font-handle :addr) (typographic :i32) (feature :i32))
  "sceFontSetupRenderScalePoint" :ret :i32 :args ((font-handle :addr) (w :f32) (h :f32))
  "sceFontStyleFrameGetEffectSlant" :ret :i32 :args ((style-frame :addr) (slant-ratio :addr))
  "sceFontStyleFrameGetEffectWeight" :ret :i32 :args ((style-frame :addr) (weight-xscale :addr) (weight-yscale :addr) (mode :addr))
  "sceFontStyleFrameGetResolutionDpi" :ret :i32 :args ((style-frame :addr) (h-dpi :addr) (v-dpi :addr))
  "sceFontStyleFrameGetScalePixel" :ret :i32 :args ((style-frame :addr) (w :addr) (h :addr))
  "sceFontStyleFrameGetScalePoint" :ret :i32 :args ((style-frame :addr) (w :addr) (h :addr))
  "sceFontStyleFrameInit" :ret :i32 :args ((style-frame :addr))
  "sceFontStyleFrameSetEffectSlant" :ret :i32 :args ((style-frame :addr) (slant-ratio :f32))
  "sceFontStyleFrameSetEffectWeight" :ret :i32 :args ((style-frame :addr) (weight-xscale :f32) (weight-yscale :f32) (mode :u32))
  "sceFontStyleFrameSetResolutionDpi" :ret :i32 :args ((style-frame :addr) (h-dpi :u32) (v-dpi :u32))
  "sceFontStyleFrameSetScalePixel" :ret :i32 :args ((style-frame :addr) (w :f32) (h :f32))
  "sceFontStyleFrameSetScalePoint" :ret :i32 :args ((style-frame :addr) (w :f32) (h :f32))
  "sceFontStyleFrameUnsetEffectSlant" :ret :i32 :args ((style-frame :addr))
  "sceFontStyleFrameUnsetEffectWeight" :ret :i32 :args ((style-frame :addr))
  "sceFontStyleFrameUnsetScale" :ret :i32 :args ((style-frame :addr))
  "sceFontSupportGlyphs" :ret :i32 :args ((support :addr))
  "sceFontSupportSystemUpdation" :ret :i32 :args ((library :addr) (version :u32))
  "sceFontWordsFindWordCharacters" :ret :i32 :args ((words :addr) (first-character :addr) (end-character :addr) (last-character :addr) (next-character :addr)))

(defhle-todo "libSceFontFt"
  "LibraryApplyGlyphAdjust"
  "LibraryCloseFont"
  "LibraryComputeLayout"
  "LibraryComputeLayoutAlt"
  "LibraryConfigureGlyph"
  "LibraryGetFaceMetric"
  "LibraryGetFaceScale"
  "LibraryGetFontMetrics"
  "LibraryGetFontStyleInformation"
  "LibraryGetGlyphIndex"
  "LibraryGetGlyphMetrics"
  "LibraryGetGlyphsCount"
  "LibraryGetOutlineProfile"
  "LibraryGetPixelResolution"
  "LibraryInit"
  "LibraryLoadGlyphCached"
  "LibraryOpenFont"
  "LibrarySetCharSizeDefaultDpi"
  "LibrarySetCharSizeWithDpi"
  "LibrarySupport"
  "LibraryTerm"
  "RendererCreate"
  "RendererDestroy"
  "RendererQuery")

(defhle-todo "libSceFontGs"
  "GnmBackendEnumerate" "GnmBackendStructureTexture" "GnmBackendTerminate" "GnmBackendUnported"
  "sceFontGraphicsGnmDrawupFillTextureImage" :ret :i32 :args ((graphics-object :addr) (surface :addr) (output :addr) (x :f32) (y :f32) (width :f32) (height :f32))
  "sceFontGraphicsGnmDrawupFillTexturePattern" :ret :i32 :args ((graphics-object :addr) (surface :addr) (format :u32) (select :u32) (dimension1 :u32) (option1 :u32) (option2 :u32) (dimension2 :u32) (output :addr))
  "sceFontGraphicsGnmSurfaceInit" :ret :i32 :args ((surface :addr) (config :addr))
  "sceFontGraphicsSequenceGetGnmCommandsForChain" :ret :i32 :args ((sequence :addr) (commands :addr) (num-commands :addr) (commands2 :addr) (num-commands2 :addr))
  "sceFontGraphicsSequenceGetGnmCommandsForSubmit" :ret :i32 :args ((sequence :addr) (commands :addr) (num-commands :addr))
  "sceFontSelectGraphicsGnm" :ret :addr :args ((index :u32)))

(defhle-todo "libSceFontGs.native"
  "Enumerate" "Initialize" "StructureTexture" "Terminate" "Unported"
  "sceFontGraphicsAgcDrawupFillTextureImage" :ret :i32 :args ((graphics-object :addr) (surface :addr) (output :addr) (x :f32) (y :f32) (width :f32) (height :f32))
  "sceFontGraphicsAgcDrawupFillTexturePattern" :ret :i32 :args ((graphics-object :addr) (surface :addr) (format :u32) (select :u32) (dimension1 :u32) (option1 :u32) (option2 :u32) (dimension2 :u32) (output :addr))
  "sceFontGraphicsAgcSurfaceInit" :ret :i32 :args ((surface :addr) (config :addr))
  "sceFontGraphicsSequenceGetAgcCommandsForJump" :ret :i32 :args ((sequence :addr) (commands :addr) (num-commands :addr) (commands2 :addr) (num-commands2 :addr))
  "sceFontGraphicsSequenceGetAgcCommandsForSubmit" :ret :i32 :args ((sequence :addr) (commands :addr) (num-commands :addr))
  "sceFontSelectGraphicsAgc" :ret :addr :args ((index :u32)))

(defhle-todo "libSceGameCustomDataDialog"
  "sceGameCustomDataDialogClose" :ret :i32 :args ()
  "sceGameCustomDataDialogGetResult" :ret :i32 :args ((result :addr))
  "sceGameCustomDataDialogGetResultA" :ret :i32 :args ((result :addr))
  "sceGameCustomDataDialogGetStatus" :ret :i32 :args ()
  "sceGameCustomDataDialogInitialize" :ret :i32 :args ()
  "sceGameCustomDataDialogOpen" :ret :i32 :args ((param :addr))
  "sceGameCustomDataDialogOpenA" :ret :i32 :args ((param :addr))
  "sceGameCustomDataDialogTerminate" :ret :i32 :args ()
  "sceGameCustomDataDialogUpdateStatus" :ret :i32 :args ())

(defhle-todo "libSceGameLiveStreaming"
  "sceGameLiveStreamingApplySocialFeedbackMessageFilter" :ret :i32 :args ()
  "sceGameLiveStreamingCheckCallback" :ret :i32 :args ()
  "sceGameLiveStreamingClearPresetSocialFeedbackCommands" :ret :i32 :args ()
  "sceGameLiveStreamingClearSocialFeedbackMessages" :ret :i32 :args ((type :i32))
  "sceGameLiveStreamingClearSpoilerTag" :ret :i32 :args ()
  "sceGameLiveStreamingEnableLiveStreaming" :ret :i32 :args ((is-enable-live-streaming :bool))
  "sceGameLiveStreamingEnableSocialFeedback" :ret :i32 :args ((enable :bool))
  "sceGameLiveStreamingGetCurrentBroadcastScreenLayout" :ret :i32 :args ()
  "sceGameLiveStreamingGetCurrentStatus" :ret :i32 :args ((status :addr))
  "sceGameLiveStreamingGetProgramInfo" :ret :i32 :args ((info :addr))
  "sceGameLiveStreamingGetSocialFeedbackMessages" :ret :i32 :args ((type :i32) (capacity :usize) (messages :addr) (acquired :addr))
  "sceGameLiveStreamingLaunchLiveViewer" :ret :i32 :args ()
  "sceGameLiveStreamingLaunchLiveViewerA" :ret :i32 :args ()
  "sceGameLiveStreamingPermitLiveStreaming" :ret :i32 :args ((permit :bool))
  "sceGameLiveStreamingPermitServerSideRecording" :ret :i32 :args ((permit :bool))
  "sceGameLiveStreamingPostSocialMessage" :ret :i32 :args ((message :addr))
  "sceGameLiveStreamingRegisterCallback" :ret :i32 :args ((callback :addr) (user-data :addr))
  "sceGameLiveStreamingScreenCloseSeparateMode" :ret :i32 :args ()
  "sceGameLiveStreamingScreenConfigureSeparateMode" :ret :i32 :args ()
  "sceGameLiveStreamingScreenInitialize" :ret :i32 :args ()
  "sceGameLiveStreamingScreenInitializeSeparateModeParameter" :ret :i32 :args ((parameter :addr))
  "sceGameLiveStreamingScreenOpenSeparateMode" :ret :i32 :args ()
  "sceGameLiveStreamingScreenSetMode" :ret :i32 :args ()
  "sceGameLiveStreamingScreenTerminate" :ret :i32 :args ()
  "sceGameLiveStreamingSetCameraFrameSetting" :ret :i32 :args ((setting :addr))
  "sceGameLiveStreamingSetDefaultServiceProviderPermission" :ret :i32 :args ()
  "sceGameLiveStreamingSetGuardAreas" :ret :i32 :args ()
  "sceGameLiveStreamingSetInvitationSessionId" :ret :i32 :args ((session-id :addr))
  "sceGameLiveStreamingSetLinkCommentPreset" :ret :i32 :args ()
  "sceGameLiveStreamingSetMaxBitrate" :ret :i32 :args ((bitrate :u32))
  "sceGameLiveStreamingSetMetadata" :ret :i32 :args ((metadata :addr))
  "sceGameLiveStreamingSetPresetSocialFeedbackCommands" :ret :i32 :args ((count :usize) (commands :addr))
  "sceGameLiveStreamingSetPresetSocialFeedbackCommandsDescription" :ret :i32 :args ((description :addr))
  "sceGameLiveStreamingSetServiceProviderPermission" :ret :i32 :args ()
  "sceGameLiveStreamingSetSpoilerTag" :ret :i32 :args ((count :usize) (tags :addr))
  "sceGameLiveStreamingSetStandbyScreenResource" :ret :i32 :args ()
  "sceGameLiveStreamingStartDebugBroadcast" :ret :i32 :args ()
  "sceGameLiveStreamingStartGenerateStandbyScreenResource" :ret :i32 :args ()
  "sceGameLiveStreamingStartSocialFeedbackMessageFiltering" :ret :i32 :args ()
  "sceGameLiveStreamingStopDebugBroadcast" :ret :i32 :args ()
  "sceGameLiveStreamingStopGenerateStandbyScreenResource" :ret :i32 :args ()
  "sceGameLiveStreamingStopSocialFeedbackMessageFiltering" :ret :i32 :args ()
  "sceGameLiveStreamingUnregisterCallback" :ret :i32 :args ())

(defhle-todo "libSceGameUpdate"
  "sceGameUpdateCheckTitle" :ret :i32 :args ())

(defhle-todo "libSceGifParser"
  "#-ZzjSDCInl4" :ret :i32 :args ()
  "#OTz-uftEt84" :ret :i32 :args ()
  "#SZeQGmAx+N0" :ret :i32 :args ((path :addr) (meta :addr))
  "#T8p1TeFElWo" :ret :i32 :args ((path :addr) (request :addr) (output :addr))
  "#WvV54DtSzmQ" :ret :i32 :args ((config :addr))
  "#YtzTVdv9KoE" :ret :i32 :args ()
  "#qiEL-fPgaAA" :ret :i32 :args ()
  "_ZN23sceMetadataReaderWriter9gifParser17gifParserFinalizeEv" :ret :i32 :args ()
  "_ZN23sceMetadataReaderWriter9gifParser19gifParserInitializeEv" :ret :i32 :args ()
  "_ZN23sceMetadataReaderWriter9gifParser21gifParserReadMetadataERKSsRKNS_8MetadataERS3_" :ret :i32 :args ()
  "_ZN23sceMetadataReaderWriter9gifParser22gifParserWriteMetadataERKSsRKNS_8MetadataE" :ret :i32 :args ()
  "_ZN23sceMetadataReaderWriter9gifParser25gifParserExtractThumbnailERKSsRNS_9ThumbnailE" :ret :i32 :args ())

(defhle-todo "libSceHmd"
  "#-Bk71lPyry4" :ret :i32 :args ()
  "#-y4OUwFf4jE" :ret :i32 :args ()
  "#IC0NGmh-zS8" :ret :i32 :args ()
  "#NY2-gYo9ihI" :ret :i32 :args ()
  "#XMutp2-o9A4" :ret :i32 :args ()
  "#Y9QDFn3AjPA" :ret :i32 :args ()
  "#aTg7K0466r8" :ret :i32 :args ()
  "#eRVgwy9PbWg" :ret :i32 :args ()
  "#mVIneDkja6c" :ret :i32 :args ()
  "#miduc55U7q8" :ret :i32 :args ()
  "#nlAZlOKJy+c" :ret :i32 :args ()
  "#ox9NqLO9LhI" :ret :i32 :args ()
  "#oxoDINgOrZk" :ret :i32 :args ()
  "#qS18I6w2SZM" :ret :i32 :args ()
  "#rczCXLh2-b4" :ret :i32 :args ()
  "#sWZSZB-mnw4" :ret :i32 :args ()
  "#smQw6nT8PcA" :ret :i32 :args ()
  "#thTykLZ-tZs" :ret :i32 :args ()
  "#uab6BzXsfkk" :ret :i32 :args ()
  "sceHmdClose" :ret :i32 :args ((handle :i32))
  "sceHmdDistortionGet2dVrCommand" :ret :i32 :args ((handle :i32) (parameter :addr) (command-buffer :addr))
  "sceHmdDistortionGetCompoundEyeCorrectionCommand" :ret :i32 :args ()
  "sceHmdDistortionGetCorrectionCommand" :ret :i32 :args ((handle :i32) (parameter :addr) (command-buffer :addr))
  "sceHmdDistortionGetWideNearCorrectionCommand" :ret :i32 :args ((handle :i32) (parameter :addr) (command-buffer :addr))
  "sceHmdDistortionGetWorkMemoryAlign" :ret :i32 :args ()
  "sceHmdDistortionGetWorkMemorySize" :ret :i32 :args ()
  "sceHmdDistortionInitialize" :ret :i32 :args ((work-memory :addr))
  "sceHmdDistortionSetOutputMinColor" :ret :i32 :args ((red :f32) (green :f32) (blue :f32))
  "sceHmdGet2DEyeOffset" :ret :i32 :args ((handle :i32) (left-offset :addr) (right-offset :addr))
  "sceHmdGet2dVrCommand" :ret :i32 :args ((handle :i32) (parameter :addr) (command-buffer :addr))
  "sceHmdGetAssyError" :ret :i32 :args ((data :addr))
  "sceHmdGetDeviceInformation" :ret :i32 :args ((info :addr))
  "sceHmdGetDeviceInformationByHandle" :ret :i32 :args ((handle :i32) (info :addr))
  "sceHmdGetDistortionCorrectionCommand" :ret :i32 :args ((handle :i32) (parameter :addr) (command-buffer :addr))
  "sceHmdGetDistortionParams" :ret :i32 :args ((parameters :addr))
  "sceHmdGetDistortionWorkMemoryAlign" :ret :i32 :args ()
  "sceHmdGetDistortionWorkMemorySize" :ret :i32 :args ()
  "sceHmdGetFieldOfView" :ret :i32 :args ((handle :i32) (field-of-view :addr))
  "sceHmdGetInertialSensorData" :ret :i32 :args ((handle :i32) (data :addr) (count :u32))
  "sceHmdGetWideNearDistortionCorrectionCommand" :ret :i32 :args ((handle :i32) (parameter :addr) (command-buffer :addr))
  "sceHmdInitialize" :ret :i32 :args ((param :addr))
  "sceHmdInitialize315" :ret :i32 :args ((param :addr))
  "sceHmdInternal3dAudioClose" :ret :i32 :args ((port :i32))
  "sceHmdInternal3dAudioOpen" :ret :i32 :args ((port :i32))
  "sceHmdInternal3dAudioSendData" :ret :i32 :args ((port :i32) (data :addr) (size :i32))
  "sceHmdInternalAnotherScreenClose" :ret :i32 :args ()
  "sceHmdInternalAnotherScreenGetAudioStatus" :ret :i32 :args ((status :addr))
  "sceHmdInternalAnotherScreenGetFadeState" :ret :i32 :args ((state :addr))
  "sceHmdInternalAnotherScreenGetVideoStatus" :ret :i32 :args ((status :addr))
  "sceHmdInternalAnotherScreenOpen" :ret :i32 :args ()
  "sceHmdInternalAnotherScreenSendAudio" :ret :i32 :args ((data :addr))
  "sceHmdInternalAnotherScreenSendVideo" :ret :i32 :args ((data :addr))
  "sceHmdInternalAnotherScreenSetFadeAndSwitch" :ret :i32 :args ((parameter :addr))
  "sceHmdInternalBindDeviceWithUserId" :ret :i32 :args ((handle :i32) (user-id :i32))
  "sceHmdInternalCheckDeviceModelMk3" :ret :i32 :args ((is-mk3 :addr))
  "sceHmdInternalCheckS3dPassModeAvailable" :ret :i32 :args ((available :addr))
  "sceHmdInternalCrashReportCancel" :ret :i32 :args ()
  "sceHmdInternalCrashReportClose" :ret :i32 :args ()
  "sceHmdInternalCrashReportOpen" :ret :i32 :args ()
  "sceHmdInternalCrashReportReadData" :ret :i32 :args ((buffer :addr) (bytes-read :addr) (buffer-size :u32))
  "sceHmdInternalCrashReportReadDataSize" :ret :i32 :args ((data-size :addr))
  "sceHmdInternalCreateSharedMemory" :ret :i32 :args ()
  "sceHmdInternalDfuCheckAfterPvt" :ret :i32 :args ((after-pvt :addr))
  "sceHmdInternalDfuCheckPartialUpdateAvailable" :ret :i32 :args ((available :addr))
  "sceHmdInternalDfuClose" :ret :i32 :args ()
  "sceHmdInternalDfuGetStatus" :ret :i32 :args ((status :addr))
  "sceHmdInternalDfuOpen" :ret :i32 :args ()
  "sceHmdInternalDfuReset" :ret :i32 :args ()
  "sceHmdInternalDfuSend" :ret :i32 :args ((data :addr))
  "sceHmdInternalDfuSendSize" :ret :i32 :args ((size :i32))
  "sceHmdInternalDfuSetMode" :ret :i32 :args ((mode :u32))
  "sceHmdInternalDfuStart" :ret :i32 :args ()
  "sceHmdInternalEventInitialize" :ret :i32 :args ()
  "sceHmdInternalGetBrightness" :ret :i32 :args ((brightness :addr))
  "sceHmdInternalGetCrashDumpInfo" :ret :i32 :args ((info :addr))
  "sceHmdInternalGetDebugMode" :ret :i32 :args ((mode :addr))
  "sceHmdInternalGetDebugSocialScreenMode" :ret :i32 :args ((mode :addr))
  "sceHmdInternalGetDebugTextMode" :ret :i32 :args ((mode :addr))
  "sceHmdInternalGetDefaultLedData" :ret :i32 :args ((handle :i32) (mask :addr) (data :addr))
  "sceHmdInternalGetDemoMode" :ret :i32 :args ((mode :addr))
  "sceHmdInternalGetDeviceInformation" :ret :i32 :args ((information :addr))
  "sceHmdInternalGetDeviceInformationByHandle" :ret :i32 :args ((handle :i32) (information :addr))
  "sceHmdInternalGetDeviceStatus" :ret :i32 :args ((status :addr))
  "sceHmdInternalGetEyeStatus" :ret :i32 :args ((handle :i32) (left :addr) (right :addr))
  "sceHmdInternalGetHmuOpticalParam" :ret :i32 :args ((parameter :addr))
  "sceHmdInternalGetHmuPowerStatusForDebug" :ret :i32 :args ((status :addr))
  "sceHmdInternalGetHmuSerialNumber" :ret :i32 :args ((serial-number :addr))
  "sceHmdInternalGetIPD" :ret :i32 :args ((distances :addr))
  "sceHmdInternalGetIpdSettingEnableForSystemService" :ret :i32 :args ((enabled :addr))
  "sceHmdInternalGetPUSerialNumber" :ret :i32 :args ((serial-number :addr))
  "sceHmdInternalGetPUVersion" :ret :i32 :args ((version :addr))
  "sceHmdInternalGetPuBuildNumber" :ret :i32 :args ((build-number :addr))
  "sceHmdInternalGetPuPositionParam" :ret :i32 :args ((parameter :addr))
  "sceHmdInternalGetPuRevision" :ret :i32 :args ((revision :addr))
  "sceHmdInternalGetRequiredPUPVersion" :ret :i32 :args ((first-version :addr) (second-version :addr))
  "sceHmdInternalGetStatusReport" :ret :i32 :args ((handle :i32) (report :addr))
  "sceHmdInternalGetTv4kCapability" :ret :i32 :args ((capability :addr))
  "sceHmdInternalGetVirtualDisplayDepth" :ret :i32 :args ((depth :addr))
  "sceHmdInternalGetVirtualDisplayHeight" :ret :i32 :args ((height :addr))
  "sceHmdInternalGetVirtualDisplaySize" :ret :i32 :args ((size :addr))
  "sceHmdInternalGetVr2dData" :ret :i32 :args ((data :addr))
  "sceHmdInternalIsCommonDlgMiniAppVr2d" :ret :bool :args ()
  "sceHmdInternalIsCommonDlgVr2d" :ret :bool :args ()
  "sceHmdInternalIsGameVr2d" :ret :bool :args ()
  "sceHmdInternalIsMiniAppVr2d" :ret :bool :args ()
  "sceHmdInternalMapSharedMemory" :ret :i32 :args ()
  "sceHmdInternalMirroringModeSetAspect" :ret :i32 :args ((aspect :addr))
  "sceHmdInternalMirroringModeSetAspectDebug" :ret :i32 :args ((aspect :addr))
  "sceHmdInternalMmapGetCount" :ret :i32 :args ()
  "sceHmdInternalMmapGetModeId" :ret :i32 :args ((mode-id :addr))
  "sceHmdInternalMmapGetSensorCalibrationData" :ret :i32 :args ((buffer :addr) (size :u32))
  "sceHmdInternalMmapIsConnect" :ret :i32 :args ()
  "sceHmdInternalPushVr2dData" :ret :i32 :args ((data :addr))
  "sceHmdInternalRegisterEventCallback" :ret :i32 :args ((callback :addr))
  "sceHmdInternalResetInertialSensor" :ret :i32 :args ()
  "sceHmdInternalResetLedForVrTracker" :ret :i32 :args ()
  "sceHmdInternalResetLedForVsh" :ret :i32 :args ()
  "sceHmdInternalSeparateModeClose" :ret :i32 :args ()
  "sceHmdInternalSeparateModeGetAudioStatus" :ret :i32 :args ((status :addr))
  "sceHmdInternalSeparateModeGetVideoStatus" :ret :i32 :args ((status :addr))
  "sceHmdInternalSeparateModeOpen" :ret :i32 :args ()
  "sceHmdInternalSeparateModeSendAudio" :ret :i32 :args ((data :addr))
  "sceHmdInternalSeparateModeSendVideo" :ret :i32 :args ((data :addr))
  "sceHmdInternalSetBrightness" :ret :i32 :args ((brightness :u8))
  "sceHmdInternalSetCrashReportCommand" :ret :i32 :args ((command :u8))
  "sceHmdInternalSetDebugGpo" :ret :i32 :args ((value :u32))
  "sceHmdInternalSetDebugMode" :ret :i32 :args ((mode :u8))
  "sceHmdInternalSetDebugSocialScreenMode" :ret :i32 :args ((mode :u8))
  "sceHmdInternalSetDebugTextMode" :ret :i32 :args ((mode :u8))
  "sceHmdInternalSetDefaultLedData" :ret :i32 :args ((handle :i32) (mask :u32) (data :addr))
  "sceHmdInternalSetDemoMode" :ret :i32 :args ((mode :u8))
  "sceHmdInternalSetDeviceConnection" :ret :i32 :args ((connection :u64))
  "sceHmdInternalSetForcedCrash" :ret :i32 :args ((mode :u8))
  "sceHmdInternalSetHmuPowerControl" :ret :i32 :args ((control :u8))
  "sceHmdInternalSetHmuPowerControlForDebug" :ret :i32 :args ((control :u8))
  "sceHmdInternalSetIPD"
  "sceHmdInternalSetIpdSettingEnableForSystemService" :ret :i32 :args ((enabled :u8))
  "sceHmdInternalSetLedOn" :ret :i32 :args ((handle :i32) (led-mask :u32))
  "sceHmdInternalSetM2LedBrightness" :ret :i32 :args ((handle :i32) (led-mask :u32) (brightness :addr))
  "sceHmdInternalSetM2LedOn" :ret :i32 :args ((handle :i32) (led-mask :u32) (brightness :u32))
  "sceHmdInternalSetPortConnection" :ret :i32 :args ((connection :u64))
  "sceHmdInternalSetPortStatus" :ret :i32 :args ((status :u64))
  "sceHmdInternalSetS3dPassMode" :ret :i32 :args ((mode :u8))
  "sceHmdInternalSetSidetone" :ret :i32 :args ((level :u8))
  "sceHmdInternalSetUserType" :ret :i32 :args ((user-type :u8))
  "sceHmdInternalSetVRMode" :ret :i32 :args ((enabled :i32))
  "sceHmdInternalSetVirtualDisplayDepth" :ret :i32 :args ((depth :u8))
  "sceHmdInternalSetVirtualDisplayHeight" :ret :i32 :args ((height :u8))
  "sceHmdInternalSetVirtualDisplaySize" :ret :i32 :args ((size :u8))
  "sceHmdInternalSocialScreenGetFadeState" :ret :i32 :args ((state :addr))
  "sceHmdInternalSocialScreenSetFadeAndSwitch" :ret :i32 :args ((parameter :addr))
  "sceHmdInternalSocialScreenSetOutput" :ret :i32 :args ((output :u32) (parameter :addr))
  "sceHmdOpen" :ret :i32 :args ((user-id :i32) (type :i32) (index :i32) (param :addr))
  "sceHmdReprojectionAddDisplayBuffer" :ret :i32 :args ((buffer-index :i32) (reserved :addr))
  "sceHmdReprojectionClearUserEventEnd" :ret :i32 :args ()
  "sceHmdReprojectionClearUserEventStart" :ret :i32 :args ()
  "sceHmdReprojectionDebugGetLastInfo" :ret :i32 :args ((info :addr))
  "sceHmdReprojectionDebugGetLastInfoMultilayer" :ret :i32 :args ((info :addr))
  "sceHmdReprojectionFinalize" :ret :i32 :args ()
  "sceHmdReprojectionFinalizeCapture" :ret :i32 :args ()
  "sceHmdReprojectionInitialize" :ret :i32 :args ((parameter :addr) (mode :u32) (reserved :addr))
  "sceHmdReprojectionInitializeCapture" :ret :i32 :args ((parameter :addr))
  "sceHmdReprojectionQueryGarlicBuffAlign" :ret :i32 :args ()
  "sceHmdReprojectionQueryGarlicBuffSize" :ret :i32 :args ()
  "sceHmdReprojectionQueryOnionBuffAlign" :ret :i32 :args ()
  "sceHmdReprojectionQueryOnionBuffSize" :ret :i32 :args ()
  "sceHmdReprojectionSetCallback" :ret :i32 :args ((parameter :addr))
  "sceHmdReprojectionSetDisplayBuffers" :ret :i32 :args ((video-out-handle :i32) (first-buffer-index :i32) (second-buffer-index :i32) (reserved :addr))
  "sceHmdReprojectionSetOutputMinColor" :ret :i32 :args ((red :f32) (green :f32) (blue :f32))
  "sceHmdReprojectionSetUserEventEnd" :ret :i32 :args ((event-queue :i64) (event-id :i32))
  "sceHmdReprojectionSetUserEventStart" :ret :i32 :args ((event-queue :i64) (event-id :i32))
  "sceHmdReprojectionStart" :ret :i32 :args ((parameter :addr) (pose :addr) (flip-arg :u64) (reserved :addr))
  "sceHmdReprojectionStart2dVr" :ret :i32 :args ((parameter :addr) (flip-arg :u64) (reserved :addr))
  "sceHmdReprojectionStartCapture" :ret :i32 :args ()
  "sceHmdReprojectionStartLiveCapture" :ret :i32 :args ((parameter :addr))
  "sceHmdReprojectionStartMultilayer" :ret :i32 :args ((layers :addr) (layer-count :u32) (submission :addr) (pose :addr) (flip-arg :u64) (reserved :addr))
  "sceHmdReprojectionStartMultilayer2" :ret :i32 :args ((layers :addr) (layer-count :u32) (submission :addr) (flip-arg :u64) (reserved :addr))
  "sceHmdReprojectionStartWideNear" :ret :i32 :args ((parameter :addr) (pose :addr) (flip-arg :u64) (reserved :addr))
  "sceHmdReprojectionStartWideNearWithOverlay" :ret :i32 :args ((parameter :addr) (pose :addr) (flip-arg :u64) (overlay :addr) (reserved :addr))
  "sceHmdReprojectionStartWithOverlay" :ret :i32 :args ((parameter :addr) (pose :addr) (flip-arg :u64) (overlay :addr) (reserved :addr))
  "sceHmdReprojectionStop" :ret :i32 :args ()
  "sceHmdReprojectionStopCapture" :ret :i32 :args ((info :addr))
  "sceHmdReprojectionStopLiveCapture" :ret :i32 :args ()
  "sceHmdReprojectionUnsetCallback" :ret :i32 :args ()
  "sceHmdReprojectionUnsetDisplayBuffers" :ret :i32 :args ()
  "sceHmdSetVr2dEnable" :ret :i32 :args ((enabled :i32))
  "sceHmdTerminate" :ret :i32 :args ())

(defhle-todo "libSceHmd2"
  "#+9XhyAIJVj4"
  "#+aadu6-ra+A"
  "#-bcWLHsdzo0"
  "#19wrIIiqFgM"
  "#2LVD1EC5SYE"
  "#4GnLHR9NJ1w"
  "#5UMB9PJA70o"
  "#5ZcObnDRBXE"
  "#6PeHcAaKYg8"
  "#6Q0Ng7OTN9o"
  "#6qWtdTHQsTk"
  "#72U64E+0z6U"
  "#7Qwh+itD9r4"
  "#9Gee0ef8a+U"
  "#9KnNj-dyASg"
  "#9kj9vw8UShQ"
  "#9oyW8puiKeI"
  "#9up+EPhw1No"
  "#A9s2j8OioPQ"
  "#AvPNn0qx4WQ"
  "#BKPR3RZ5aO4"
  "#BWqcwjCozzI"
  "#Bf87AL6zWxU"
  "#CBkVZi9WhVo"
  "#CKlkvNngofQ"
  "#CWPkBm3EXQA"
  "#Dih+Odk+RC0"
  "#E8hDydLjsSs"
  "#EVECbTvBezo"
  "#Ec6R1zHrEmA"
  "#FBUEhH9tQ1A"
  "#FRoSjceDv10"
  "#FgnTiwwGSzk"
  "#GLtAhJ6E2io"
  "#IRMUFu+uG5s"
  "#Ijl+flgyR7Q"
  "#Im0qL0j9Ubg"
  "#IsC4R4bZFVU"
  "#J44idh9izZM"
  "#JJKY-BtQJLg"
  "#JzwpZOemDO8"
  "#KeDLkkp62Gg"
  "#MNtiJTDOPAU"
  "#MTuFeL9184E"
  "#MXhloJ6Iw3w"
  "#Ng8zEkGxDNs"
  "#NmKIfVxr2s0"
  "#NpZHgvSYgEA"
  "#PPX68fNToFM"
  "#PRz7TdBGUI0"
  "#PcdNgERzCos"
  "#Prx62Z9TC9M" :ret :i32 :args ()
  "#Ps0wAvYaa1E"
  "#Qta2bkstbFk"
  "#RFn39VCHjGY"
  "#RnieDDp5ge4"
  "#TJpyGGP9YEY"
  "#UbHtTtGRplE"
  "#UxMg7iL4nRs"
  "#W-ZIlUXcrNA"
  "#XKt7w1MODFY"
  "#Y5s22M-qUDA"
  "#YIgtmrL+HLY"
  "#Yub1MF58jfY"
  "#Z389vAm47Ys"
  "#ZIkYdfc5p1o" :ret :i32 :args ()
  "#aGOWaEeg04I"
  "#aaP4dnR4q-0"
  "#b0H-n-tUk0U"
  "#cDcrvEG8j8k"
  "#cFVyjHBpUUU"
  "#cdwAKBZLXjs"
  "#ciusPdJKjSU"
  "#ckTbKTX4KZg"
  "#d3SEIYTP6wc"
  "#dvGkONYMdJg"
  "#fY41qRGCvTM"
  "#hvGZSIlA7lk" :ret :i32 :args ()
  "#jM3NEJA11yw"
  "#kLnMR8oQ1MY"
  "#kMz4rbBxvjo"
  "#kTIDrDLzMv0"
  "#kozvHBNyxf0"
  "#lEU0TeUoGwI"
  "#m35gtHuanXU"
  "#mPPGgjyJrCI"
  "#mt1yhLrXOMk" :ret :i32 :args ()
  "#n9wYmNVt6S4"
  "#nScCT0OPU0o"
  "#ncjX9d3mc0M"
  "#oacDkQkinLo"
  "#oaqdSJw+HVY"
  "#omimgG5itSs"
  "#pUm8t8xWhFg"
  "#pmmNM06rLqU"
  "#qlzgyG3s0RY"
  "#qug-eu8URpA" :ret :i32 :args ()
  "#rmaZr-K8c+s" :ret :i32 :args ()
  "#sJAiB-6p55U"
  "#tTJ04SrBT8U"
  "#tWJPX2ycRMM"
  "#wDDAIxOeaqg"
  "#wQ44gBwBw44"
  "#wiv8+7ogrq0"
  "#xEQkSb2WJ7Y"
  "#xNBSz8xrGdk"
  "#xQs62qCk1EI"
  "#y0VEHlxFQFs" :ret :i32 :args ()
  "#yUVPfN-jRIU"
  "#yur+xPdWPAg"
  "#zNc9IkgawMI"
  "#zROtb46jTj4"
  "#zn7PHGzzEyI"
  "Hmd2BeforeInitializeError0004" :ret :i32 :args ()
  "Hmd2BeforeInitializeError002C" :ret :i32 :args ()
  "Hmd2BeforeInitializeError1002" :ret :i32 :args ()
  "Hmd2BeforeInitializeError1003" :ret :i32 :args ()
  "Hmd2BeforeInitializeMinusOne" :ret :i32 :args ()
  "Hmd2BeforeInitializeNotInitialized" :ret :i32 :args ()
  "Hmd2BeforeInitializeParameterInvalid" :ret :i32 :args ()
  "Hmd2BeforeInitializeParameterNull" :ret :i32 :args ()
  "Hmd2BeforeInitializeReprojectionNotInitialized" :ret :i32 :args ()
  "Hmd2BeforeInitializeValue0400" :ret :i32 :args ()
  "Hmd2BeforeInitializeValue20000" :ret :i32 :args ()
  "Hmd2BeforeInitializeZero" :ret :i32 :args ()
  "Hmd2CheckAllSixThenZero" :ret :i32 :args ((a0 :addr) (a1 :addr) (a2 :addr) (a3 :addr) (a4 :addr) (a5 :addr))
  "Hmd2CheckFirstAndThirdThenError1003" :ret :i32 :args ((a0 :addr) (a1 :addr) (a2 :addr))
  "Hmd2CheckFirstAndThirdThenZero" :ret :i32 :args ((a0 :addr) (a1 :addr) (a2 :addr))
  "Hmd2CheckFirstThenError0004" :ret :i32 :args ((a0 :addr))
  "Hmd2CheckFirstThenError1002" :ret :i32 :args ((a0 :addr))
  "Hmd2CheckFirstThenError1003" :ret :i32 :args ((a0 :addr))
  "Hmd2CheckFirstThenError1010" :ret :i32 :args ((a0 :addr))
  "Hmd2CheckFirstThenError800d0203" :ret :i32 :args ((a0 :addr))
  "Hmd2CheckFirstThenMinusOne" :ret :i32 :args ((a0 :addr))
  "Hmd2CheckFirstThenParameterInvalid" :ret :i32 :args ((a0 :addr))
  "Hmd2CheckFirstThenZero" :ret :i32 :args ((a0 :addr))
  "Hmd2CheckFirstTwoThenError1002" :ret :i32 :args ((a0 :addr) (a1 :addr))
  "Hmd2CheckFirstTwoThenError1003" :ret :i32 :args ((a0 :addr) (a1 :addr))
  "Hmd2CheckFirstTwoThenParameterInvalid" :ret :i32 :args ((a0 :addr) (a1 :addr))
  "Hmd2CheckSecondThenError002C" :ret :i32 :args ((a0 :addr) (a1 :addr))
  "Hmd2CheckSecondThenError1002" :ret :i32 :args ((a0 :addr) (a1 :addr))
  "Hmd2CheckSecondThenInvalidHandle" :ret :i32 :args ((a0 :addr) (a1 :addr))
  "Hmd2CheckSecondThenParameterInvalid" :ret :i32 :args ((a0 :addr) (a1 :addr))
  "Hmd2IndexZeroCheckSecondThenZero" :ret :i32 :args ((a0 :u64) (a1 :addr))
  "Hmd2SlotUpTo1CheckSecondThenError1002" :ret :i32 :args ((a0 :u64) (a1 :addr))
  "Hmd2SlotUpTo1ThenError1002" :ret :i32 :args ((a0 :u64))
  "Hmd2SlotUpTo1ThenMinusOne" :ret :i32 :args ((a0 :u64))
  "Hmd2SlotUpTo2CheckSecondThenError002C" :ret :i32 :args ((a0 :u64) (a1 :addr))
  "Hmd2SlotUpTo2ThenError1002" :ret :i32 :args ((a0 :u64))
  "Hmd2SlotUpTo2ThenError1003" :ret :i32 :args ((a0 :u64))
  "Hmd2SlotUpTo2ThenMinusOne" :ret :i32 :args ((a0 :u64))
  "Hmd2SlotUpTo3CheckSecondThirdThenZero" :ret :i32 :args ((a0 :u64) (a1 :addr) (a2 :addr))
  "Hmd2WriteFourConstants" :ret :i32 :args ((a0 :addr))
  "Hmd2WriteSixHalvesThenInvalidHandle" :ret :i32 :args ((a0 :u64) (a1 :addr))
  "Hmd2WriteSize0x2000Align0x100" :ret :i32 :args ((a0 :addr) (a1 :addr))
  "Hmd2WriteStateTwo" :ret :i32 :args ((a0 :addr))
  "Hmd2WriteTwelveHalvesThenInvalidHandle" :ret :i32 :args ((a0 :u64) (a1 :addr))
  "sceHmd2Close" :ret :i32 :args ((handle :i32))
  "sceHmd2GazeActivateGazeTracking" :ret :i32 :args ((mode :i32))
  "sceHmd2GazeGetCalibrationData" :ret :i32 :args ((type :i32) (data :addr))
  "sceHmd2GazeGetCalibrationDataMaxSize" :ret :i32 :args ((type :i32) (size :addr))
  "sceHmd2GazeGetDeviceStatus" :ret :i32 :args ((status :addr))
  "sceHmd2GazeGetEnabledEye" :ret :i32 :args ((a0 :addr))
  "sceHmd2GazeGetUserCalibrationStatus" :ret :i32 :args ((status :addr))
  "sceHmd2GazeInsertRawDataWithHandle" :ret :i32 :args ((handle :i32) (data :addr))
  "sceHmd2GazeObjectSelectionGetSelectedObject" :ret :i32 :args ((parameter :addr) (result :addr))
  "sceHmd2GazeObjectSelectionInitialize" :ret :i32 :args ((parameter :addr))
  "sceHmd2GazeObjectSelectionQueryMemory" :ret :i32 :args ((parameter :addr) (info :addr))
  "sceHmd2GazeObjectSelectionTerminate" :ret :i32 :args ()
  "sceHmd2GazeSetEnabledEye" :ret :i32 :args ((eye :i32))
  "sceHmd2GazeSetUserCalibrationData" :ret :i32 :args ((data :addr))
  "sceHmd2GazeSetUserCalibrationPoint"
  "sceHmd2GazeStartUserCalibration" :ret :i32 :args ()
  "sceHmd2GazeStopUserCalibration" :ret :i32 :args ()
  "sceHmd2GetFieldOfView" :ret :i32 :args ((handle :i32) (field-of-view :addr))
  "sceHmd2InternalBindDeviceWithUserId" :ret :i32 :args ()
  "sceHmd2InternalClearTrackerFts" :ret :i32 :args ()
  "sceHmd2InternalCrashReportClose" :ret :i32 :args ()
  "sceHmd2InternalCrashReportOpen" :ret :i32 :args ()
  "sceHmd2InternalCreateSharedMemory" :ret :i32 :args ()
  "sceHmd2InternalDecryptData" :ret :i32 :args ()
  "sceHmd2InternalDfuCheckAfterPvt" :ret :i32 :args ((a0 :addr))
  "sceHmd2InternalDfuClose" :ret :i32 :args ()
  "sceHmd2InternalDfuGetStatus" :ret :i32 :args ((a0 :addr))
  "sceHmd2InternalDfuGetUpdateStatus" :ret :i32 :args ((a0 :addr))
  "sceHmd2InternalDfuOpen" :ret :i32 :args ()
  "sceHmd2InternalDfuSend" :ret :i32 :args ()
  "sceHmd2InternalDfuStart" :ret :i32 :args ()
  "sceHmd2InternalGazeClose" :ret :i32 :args ()
  "sceHmd2InternalGazeOpen" :ret :i32 :args ()
  "sceHmd2InternalGazeReadStatus" :ret :i32 :args ((a0 :addr))
  "sceHmd2InternalGazeStart" :ret :i32 :args ()
  "sceHmd2InternalGazeStop" :ret :i32 :args ()
  "sceHmd2InternalGenDataClose" :ret :i32 :args ()
  "sceHmd2InternalGenDataOpen" :ret :i32 :args ()
  "sceHmd2InternalGenDataStart" :ret :i32 :args ()
  "sceHmd2InternalGenDataStop" :ret :i32 :args ()
  "sceHmd2InternalGetDeviceId" :ret :i32 :args ()
  "sceHmd2InternalGetDeviceInformation" :ret :i32 :args ()
  "sceHmd2InternalGetFakeLensSeparationDistance" :ret :i32 :args ((a0 :addr))
  "sceHmd2InternalGetFlipInfo" :ret :i32 :args ()
  "sceHmd2InternalGetFwVersion" :ret :i32 :args ((a0 :addr))
  "sceHmd2InternalGetMirroringMode" :ret :i32 :args ()
  "sceHmd2InternalGetOpticalParam" :ret :i32 :args ((a0 :addr))
  "sceHmd2InternalGetRequiredPUPVersion" :ret :i32 :args ((a0 :addr))
  "sceHmd2InternalGetSlamCommand" :ret :i32 :args ((a0 :addr))
  "sceHmd2InternalGetStatus" :ret :i32 :args ()
  "sceHmd2InternalGetTrackerFtsData" :ret :i32 :args ((a0 :addr))
  "sceHmd2InternalGetVr2dData" :ret :i32 :args ()
  "sceHmd2InternalGetVrMode" :ret :i32 :args ((a0 :addr))
  "sceHmd2InternalImageClose" :ret :i32 :args ()
  "sceHmd2InternalImageCloseBySlot" :ret :i32 :args ()
  "sceHmd2InternalImageGetAverageLuminance" :ret :i32 :args ((a0 :addr) (a1 :addr))
  "sceHmd2InternalImageGetFrameData" :ret :i32 :args ((a0 :addr) (a1 :addr))
  "sceHmd2InternalImageGetMemoryLayout" :ret :i32 :args ((a0 :addr))
  "sceHmd2InternalImageOpen" :ret :i32 :args ()
  "sceHmd2InternalImageOpenBySlot" :ret :i32 :args ()
  "sceHmd2InternalImageReadData" :ret :i32 :args ((a0 :addr))
  "sceHmd2InternalImageSetConfig" :ret :i32 :args ((a0 :addr))
  "sceHmd2InternalImageSetConfigBySlot" :ret :i32 :args ((a0 :u64))
  "sceHmd2InternalImageStart" :ret :i32 :args ()
  "sceHmd2InternalImageStart2" :ret :i32 :args ((a0 :addr))
  "sceHmd2InternalImageStartBySlot" :ret :i32 :args ()
  "sceHmd2InternalImageStop" :ret :i32 :args ()
  "sceHmd2InternalImageStopBySlot" :ret :i32 :args ()
  "sceHmd2InternalIsCommonDlgMiniAppVr2d" :ret :i32 :args ()
  "sceHmd2InternalIsCommonDlgVr2d" :ret :i32 :args ()
  "sceHmd2InternalIsGameVr2d" :ret :i32 :args ()
  "sceHmd2InternalIsMiniAppVr2d" :ret :i32 :args ()
  "sceHmd2InternalLedDetectorClose" :ret :i32 :args ()
  "sceHmd2InternalLedDetectorCloseBySlot" :ret :i32 :args ()
  "sceHmd2InternalLedDetectorOpen" :ret :i32 :args ()
  "sceHmd2InternalLedDetectorOpenBySlot" :ret :i32 :args ()
  "sceHmd2InternalLedDetectorSetIrCameraConfigBySlot" :ret :i32 :args ((a0 :u64))
  "sceHmd2InternalLedDetectorSetPriorityConfigBySlot" :ret :i32 :args ((a0 :u64))
  "sceHmd2InternalLedDetectorStart" :ret :i32 :args ()
  "sceHmd2InternalLedDetectorStartBySlot" :ret :i32 :args ()
  "sceHmd2InternalLedDetectorStop" :ret :i32 :args ()
  "sceHmd2InternalLedDetectorStopBySlot" :ret :i32 :args ()
  "sceHmd2InternalMapSharedMemory" :ret :i32 :args ()
  "sceHmd2InternalOpen" :ret :i32 :args ()
  "sceHmd2InternalPowerEventInitialize" :ret :i32 :args ()
  "sceHmd2InternalPushVr2dData" :ret :i32 :args ((a0 :addr) (a1 :addr) (a2 :addr) (a3 :addr) (a4 :addr) (a5 :addr))
  "sceHmd2InternalRegisterVibrationCallback" :ret :i32 :args ()
  "sceHmd2InternalRelocalizerClose" :ret :i32 :args ()
  "sceHmd2InternalRelocalizerGetVersion" :ret :i32 :args ((a0 :addr))
  "sceHmd2InternalRelocalizerOpen" :ret :i32 :args ()
  "sceHmd2InternalRelocalizerReadData" :ret :i32 :args ((a0 :addr))
  "sceHmd2InternalRelocalizerReadData2" :ret :i32 :args ((a0 :addr))
  "sceHmd2InternalRelocalizerReadDataAsync" :ret :i32 :args ((a0 :addr))
  "sceHmd2InternalRelocalizerSetResultData" :ret :i32 :args ()
  "sceHmd2InternalRelocalizerStart" :ret :i32 :args ()
  "sceHmd2InternalRelocalizerStop" :ret :i32 :args ()
  "sceHmd2InternalResetViewPosition" :ret :i32 :args ()
  "sceHmd2InternalSetBrightness" :ret :i32 :args ()
  "sceHmd2InternalSetBudgetMode" :ret :i32 :args ()
  "sceHmd2InternalSetCameraSeeThroughMode" :ret :i32 :args ()
  "sceHmd2InternalSetCameraSeeThroughParam" :ret :i32 :args ((a0 :addr))
  "sceHmd2InternalSetDeviceConnection" :ret :i32 :args ()
  "sceHmd2InternalSetFakeLensSeparationDistance" :ret :i32 :args ()
  "sceHmd2InternalSetForceIcon" :ret :i32 :args ()
  "sceHmd2InternalSetHomeCalibration" :ret :i32 :args ((a0 :addr))
  "sceHmd2InternalSetPortConnection" :ret :i32 :args ()
  "sceHmd2InternalSetPortStatus" :ret :i32 :args ()
  "sceHmd2InternalSetPositionResetIcon" :ret :i32 :args ()
  "sceHmd2InternalSetPowerOff" :ret :i32 :args ()
  "sceHmd2InternalSetSidetone" :ret :i32 :args ()
  "sceHmd2InternalSetSlamCommand" :ret :i32 :args ()
  "sceHmd2InternalSetVibrationMode" :ret :i32 :args ()
  "sceHmd2InternalSetVirtualDisplaySize" :ret :i32 :args ((a0 :addr))
  "sceHmd2InternalSetVolume" :ret :i32 :args ()
  "sceHmd2InternalSlamTraceClose" :ret :i32 :args ()
  "sceHmd2InternalSlamTraceOpen" :ret :i32 :args ()
  "sceHmd2InternalSlamTraceStart" :ret :i32 :args ()
  "sceHmd2InternalSlamTraceStop" :ret :i32 :args ()
  "sceHmd2InternalTrackingClose" :ret :i32 :args ()
  "sceHmd2InternalTrackingOpen" :ret :i32 :args ()
  "sceHmd2InternalTrackingReadData" :ret :i32 :args ((a0 :addr))
  "sceHmd2InternalTrackingReadData2" :ret :i32 :args ((a0 :addr))
  "sceHmd2InternalTrackingStart" :ret :i32 :args ()
  "sceHmd2InternalTrackingStop" :ret :i32 :args ()
  "sceHmd2InternalUnregisterVibrationCallback" :ret :i32 :args ()
  "sceHmd2ReprojectionClear" :ret :i32 :args ()
  "sceHmd2ReprojectionClearUserEventEnd" :ret :i32 :args ()
  "sceHmd2ReprojectionClearUserEventStart" :ret :i32 :args ()
  "sceHmd2ReprojectionDisableMirroring" :ret :i32 :args ()
  "sceHmd2ReprojectionDisableVrMode" :ret :i32 :args ()
  "sceHmd2ReprojectionEnableMirroring" :ret :i32 :args ((parameter :addr))
  "sceHmd2ReprojectionGetCurrentOutput" :ret :i32 :args ((output :addr))
  "sceHmd2ReprojectionGetMirroringDisplayBufferSizeAlign"
  "sceHmd2ReprojectionGetMirroringWorkMemorySizeAlign"
  "sceHmd2ReprojectionQueryBufferSizeAlign"
  "sceHmd2ReprojectionQueryDisplayBufferSizeAlign"
  "sceHmd2ReprojectionQuerySeeThroughBufferSizeAlign"
  "sceHmd2ReprojectionSeeThroughDraw" :ret :i32 :args ()
  "sceHmd2ReprojectionSeeThroughIC" :ret :i32 :args ()
  "sceHmd2ReprojectionSet" :ret :i32 :args ()
  "sceHmd2ReprojectionSetAllowPositionalReprojection" :ret :i32 :args ((mode :u8))
  "sceHmd2ReprojectionSetEventGpuEnd" :ret :i32 :args ((queue :i64) (event-id :i32))
  "sceHmd2ReprojectionSetEventGpuStart" :ret :i32 :args ((queue :i64) (event-id :i32))
  "sceHmd2ReprojectionSetMirroringOption" :ret :i32 :args ((option :addr))
  "sceHmd2ReprojectionSetParamWithBuffer" :ret :i32 :args ((buffer-set-id :u32) (frame-id :u64) (parameter :addr) (reserved :u64))
  "sceHmd2ReprojectionSetUserEventEnd" :ret :i32 :args ((queue :i64) (event-id :i32))
  "sceHmd2ReprojectionSetUserEventStart" :ret :i32 :args ((queue :i64) (event-id :i32))
  "sceHmd2ReprojectionTerminate" :ret :i32 :args ()
  "sceHmd2ReprojectionVideoOutEq" :ret :i32 :args ()
  "sceHmd2ReprojectionWaitShader" :ret :i32 :args ()
  "sceHmd2RpeorjectionSetParam" :ret :i32 :args ()
  "sceHmd2SeeThroughCallbackGetPoseDataFunc" :ret :i32 :args ()
  "sceHmd2SetFieldOfView" :ret :i32 :args ((field-of-view :addr))
  "sceHmd2SetIpdOffset" :ret :i32 :args ((enabled :u8) (offset :f32))
  "sceHmd2Terminate" :ret :i32 :args ())

(defhle-todo "libSceHmdSetupDialog"
  "sceHmdSetupDialogClose" :ret :i32 :args ()
  "sceHmdSetupDialogGetResult" :ret :i32 :args ((result :addr))
  "sceHmdSetupDialogGetStatus" :ret :i32 :args ()
  "sceHmdSetupDialogInitialize" :ret :i32 :args ()
  "sceHmdSetupDialogOpen" :ret :i32 :args ((param :addr))
  "sceHmdSetupDialogTerminate" :ret :i32 :args ()
  "sceHmdSetupDialogUpdateStatus" :ret :i32 :args ())

(defhle-todo "libSceImeDialog"
  "sceImeDialogForTestFunction" :ret :i32 :args ()
  "sceImeDialogForceClose" :ret :i32 :args ()
  "sceImeDialogGetCurrentStarState" :ret :i32 :args ((state :i64))
  "sceImeDialogInitInternal" :ret :i32 :args ((param :addr) (extended :addr))
  "sceImeDialogInitInternalWithSubInfo" :ret :i32 :args ((param :addr) (extended :addr) (sub-info :addr))
  "sceImeDialogSetPanelPosition" :ret :i32 :args ((a0 :i32) (a1 :i32)))

(defhle-todo "libSceInvitationDialog"
  "sceInvitationDialogClose" :ret :i32 :args ()
  "sceInvitationDialogGetResult" :ret :i32 :args ((result :addr))
  "sceInvitationDialogGetResultA" "sceInvitationDialogGetStatus"
  "sceInvitationDialogInitialize" :ret :i32 :args ()
  "sceInvitationDialogOpen" :ret :i32 :args ((param :addr))
  "sceInvitationDialogOpenA"
  "sceInvitationDialogTerminate" :ret :i32 :args ()
  "sceInvitationDialogUpdateStatus" :ret :i32 :args ())

(defhle-todo "libSceJobManager"
  "ComputeHandlerEntry" "WorkerEntry"
  "_ZN3sce3Job10JobManager10initializeEPvmjjPKNS1_12ConfigParamsE" :ret :i32 :args ((self :addr) (memory :addr) (memory-size :u64) (workers :u32) (sequences :u32) (config :addr))
  "_ZN3sce3Job10JobManager10initializeEPvmjjjmPKNS1_12ConfigParamsE" :ret :i32 :args ((self :addr) (memory :addr) (memory-size :u64) (workers :u32) (sequences :u32) (compute-sequences :u32) (compute-queue-mask :u64) (config :addr))
  "_ZN3sce3Job10JobManager24setPersistentThreadCountEj" :ret :i32 :args ((self :addr) (count :u32))
  "_ZN3sce3Job10JobManager27calculateRequiredMemorySizeEPKNS1_21MemorySizeQueryParamsE" :ret :u64 :args ((params :addr))
  "_ZN3sce3Job10JobManager27getSequenceFactoryInterfaceENS1_8PriorityE" :ret :addr :args ((self :addr) (priority :u32))
  "_ZN3sce3Job10JobManager34getUnifiedSequenceFactoryInterfaceENS1_8PriorityE" :ret :addr :args ((self :addr) (priority :u32))
  "_ZN3sce3Job10JobManager8shutdownEv" :ret :i32 :args ((self :addr))
  "_ZN3sce3Job10JobManagerC1Ev" :ret :void :args ((self :addr))
  "_ZN3sce3Job10JobManagerC2Ev" :ret :void :args ((self :addr))
  "_ZN3sce3Job10JobManagerD1Ev" :ret :void :args ((self :addr))
  "_ZN3sce3Job10JobManagerD2Ev" :ret :void :args ((self :addr)))

(defhle-todo "libSceJpegDec"
  "sceJpegDecDecodeWithInputControl" :ret :i32 :args ((handle :addr) (param :addr) (image-info :addr)))

(defhle-todo "libSceJpegParser"
  "#-0oLMyS3AcA" "#cT6Gbjt5xYE"
  "#v3aOHSEXfjo" :ret :i32 :args ((config :addr))
  "_ZN23sceMetadataReaderWriter10jpegParser18jpegParserFinalizeEv" :ret :i32 :args ()
  "_ZN23sceMetadataReaderWriter10jpegParser20jpegParserInitializeEv" :ret :i32 :args ()
  "_ZN23sceMetadataReaderWriter10jpegParser22jpegParserReadMetadataERKSsRKNS_8MetadataERS3_" :ret :i32 :args ()
  "_ZN23sceMetadataReaderWriter10jpegParser23jpegParserWriteMetadataERKSsRKNS_8MetadataE" :ret :i32 :args ()
  "_ZN23sceMetadataReaderWriter10jpegParser26jpegParserExtractThumbnailERKSsRNS_9ThumbnailE" :ret :i32 :args ())

(defhle-todo "libSceJson"
  "_ZN3sce4Json5Value10referValueERKSbIcSt11char_traitsIcENS0_8StlAllocIcEEE" :ret :i32 :args ()
  "_ZN3sce4Json5Value18serialize_internalERSbIcSt11char_traitsIcENS0_8StlAllocIcEEEPFiS7_PvES8_PS1_" :ret :i32 :args ()
  "_ZN3sce4Json5Value3setERKSbIcSt11char_traitsIcENS0_8StlAllocIcEEE" :ret :i32 :args ()
  "_ZN3sce4Json5Value3setERKSt3mapISbIcSt11char_traitsIcENS0_8StlAllocIcEEES1_St4lessIS7_ENS5_ISt4pairIS7_S1_EEEE" :ret :i32 :args ()
  "_ZN3sce4Json5Value3setERKSt4listIS1_NS0_8StlAllocIS1_EEE" :ret :i32 :args ()
  "_ZN3sce4Json5Value9serializeERSbIcSt11char_traitsIcENS0_8StlAllocIcEEE" :ret :i32 :args ()
  "_ZN3sce4Json5Value9serializeERSbIcSt11char_traitsIcENS0_8StlAllocIcEEEPFiS7_PvES8_" :ret :i32 :args ()
  "_ZN3sce4Json5Value9setParentEPKS1_" :ret :i32 :args ()
  "_ZN3sce4Json5ValueC1ERKSbIcSt11char_traitsIcENS0_8StlAllocIcEEE" :ret :i32 :args ()
  "_ZN3sce4Json5ValueC1ERKSt3mapISbIcSt11char_traitsIcENS0_8StlAllocIcEEES1_St4lessIS7_ENS5_ISt4pairIS7_S1_EEEE" :ret :i32 :args ()
  "_ZN3sce4Json5ValueC1ERKSt4listIS1_NS0_8StlAllocIS1_EEE" :ret :i32 :args ()
  "_ZN3sce4Json5ValueC2ERKSbIcSt11char_traitsIcENS0_8StlAllocIcEEE" :ret :i32 :args ()
  "_ZN3sce4Json5ValueC2ERKSt3mapISbIcSt11char_traitsIcENS0_8StlAllocIcEEES1_St4lessIS7_ENS5_ISt4pairIS7_S1_EEEE" :ret :i32 :args ()
  "_ZN3sce4Json5ValueC2ERKSt4listIS1_NS0_8StlAllocIS1_EEE" :ret :i32 :args ()
  "_ZN3sce4Json6Parser10parseArrayERNS0_5ValueERNS0_11InputStreamEPS2_" :ret :i32 :args ()
  "_ZN3sce4Json6Parser10parseValueERNS0_5ValueERNS0_11InputStreamEPS2_" :ret :i32 :args ()
  "_ZN3sce4Json6Parser11parseNumberERNS0_5ValueERNS0_11InputStreamEPS2_" :ret :i32 :args ()
  "_ZN3sce4Json6Parser11parseObjectERNS0_5ValueERNS0_11InputStreamEPS2_" :ret :i32 :args ()
  "_ZN3sce4Json6Parser11parseStringERNS0_5ValueERNS0_11InputStreamEPS2_" :ret :i32 :args ()
  "_ZN3sce4Json6Parser11parseStringERSbIcSt11char_traitsIcENS0_8StlAllocIcEEERNS0_11InputStreamE" :ret :i32 :args ()
  "_ZN3sce4Json6Parser12parseQuadHexERNS0_11InputStreamE" :ret :i32 :args ()
  "_ZN3sce4Json6Parser14parseCodePointERSbIcSt11char_traitsIcENS0_8StlAllocIcEEERNS0_11InputStreamE" :ret :i32 :args ()
  "_ZN3sce4Json9RootParamC1Ev" :ret :i32 :args ()
  "_ZN3sce4Json9RootParamC2Ev" :ret :i32 :args ()
  "_ZN3sce4Json9RootParamD1Ev" :ret :i32 :args ()
  "_ZN3sce4Json9RootParamD2Ev" :ret :i32 :args ()
  "_ZNK3sce4Json5Value7getRootEv" :ret :i32 :args ()
  "_ZNK3sce4Json5Value8getValueERKSbIcSt11char_traitsIcENS0_8StlAllocIcEEE" :ret :i32 :args ()
  "_ZNK3sce4Json5Value8toStringERSbIcSt11char_traitsIcENS0_8StlAllocIcEEE" :ret :i32 :args ()
  "_ZNK3sce4Json5ValueixERKSbIcSt11char_traitsIcENS0_8StlAllocIcEEE" :ret :i32 :args ())

(defhle-todo "libSceJson2"
  "JsonMemAllocatorPureVirtual" "Read" "RttiAllocateMemory" "RttiDelete" "RttiDestroy" "RttiFreeMemory"
  "RttiNotifyError" "SerializationSucceeded"
  "_ZN3sce4Json12MemAllocator11notifyErrorEimPv" :ret :void :args ((self :addr) (error :i32) (size :usize) (user-data :addr))
  "_ZN3sce4Json12MemAllocatorD0Ev" :ret :i32 :args ()
  "_ZN3sce4Json12MemAllocatorD1Ev" :ret :void :args ((a0 :addr))
  "_ZN3sce4Json5Array5eraseERKNS1_8iteratorE" :ret :addr :args ((result :addr) (self :addr) (position :addr))
  "_ZN3sce4Json5Array6insertERKNS1_8iteratorERKNS0_5ValueE" :ret :addr :args ((result :addr) (self :addr) (position :addr) (value :addr))
  "_ZN3sce4Json5Value21setNullAccessCallBackEPFRKS1_NS0_9ValueTypeEPS2_PvES6_" :ret :i32 :args ((self :addr) (callback :addr) (context :addr))
  "_ZN3sce4Json5Value22setSpecialFloatHandlerEPFKS1_NS0_12FunctionTypeEdPS2_PvPbES5_" :ret :i32 :args ((self :addr) (handler :addr) (context :addr))
  "_ZN3sce4Json5Value22setTypeMismatchHandlerEPFRKS1_NS0_9ValueTypeEPS2_S5_PvES6_" :ret :i32 :args ((self :addr) (handler :addr) (context :addr))
  "_ZN3sce4Json5Value30setElementAccessFailureHandlerEPFviPKNS0_6StringEPKmPKS1_S8_PvES9_" :ret :i32 :args ((self :addr) (handler :addr) (context :addr))
  "_ZN3sce4Json5Value4swapERS1_" :ret :void :args ((self :addr) (other :addr))
  "_ZN3sce4Json5Value9serializeEPFiRNS0_6StringEPvES4_" :ret :i32 :args ((self :addr) (callback :addr) (context :addr))
  "_ZN3sce4Json5Value9serializeERNS0_6StringEPFiS3_PvES4_" :ret :i32 :args ((self :addr) (output :addr) (callback :addr) (context :addr))
  "_ZN3sce4Json6Object4PairC1ERKNS0_6StringERKNS0_5ValueE" :ret :void :args ((self :addr) (key :addr) (value :addr))
  "_ZN3sce4Json6Object4PairC1Ev" :ret :void :args ((self :addr))
  "_ZN3sce4Json6Object4PairC2ERKNS0_6StringERKNS0_5ValueE" :ret :void :args ((self :addr) (key :addr) (value :addr))
  "_ZN3sce4Json6Object4PairC2Ev" :ret :void :args ((self :addr))
  "_ZN3sce4Json6Object4PairD1Ev" :ret :void :args ((self :addr))
  "_ZN3sce4Json6Object4PairD2Ev" :ret :void :args ((self :addr))
  "_ZN3sce4Json6Object6insertERKNS1_4PairE" :ret :addr :args ((result :addr) (self :addr) (pair :addr))
  "_ZN3sce4Json6Parser5parseERNS0_5ValueEPFiRcPvES5_" :ret :i32 :args ((out :addr) (read :addr) (context :addr)))

(defhle-todo "libSceKeyboard"
  "#l76jptHfizM" :ret :i32 :args ()
  "sceDbgKeyboardClose" :ret :i32 :args ((handle :i32))
  "sceDbgKeyboardGetHandle" :ret :i32 :args ((user-id :i32) (type :i32) (index :i32))
  "sceDbgKeyboardGetKey2Char" :ret :i32 :args ((handle :i32) (arrange :i32) (led :u8) (modifier-key :u8) (key-code :u16) (char-data :addr))
  "sceDbgKeyboardInit" :ret :i32 :args ()
  "sceDbgKeyboardOpen" :ret :i32 :args ((user-id :i32) (type :i32) (index :i32) (param :addr))
  "sceDbgKeyboardRead" :ret :i32 :args ((handle :i32) (data :addr) (num :i32))
  "sceDbgKeyboardReadState" :ret :i32 :args ((handle :i32) (data :addr))
  "sceKeyboardConnectPort" :ret :i32 :args ((first :i32) (second :i32))
  "sceKeyboardDeviceOpen" :ret :i32 :args ((device-id :u64) (index :i32) (options :u32))
  "sceKeyboardDisconnectDevice" :ret :i32 :args ((device-id :i32))
  "sceKeyboardDisconnectPort" :ret :i32 :args ((first :i32) (second :i32))
  "sceKeyboardGetDeviceInfo" :ret :i32 :args ((device-id :i32) (info :addr))
  "sceKeyboardMbusInit" :ret :i32 :args ()
  "sceKeyboardPadEmulateClose" :ret :i32 :args ()
  "sceKeyboardPadEmulateOpen" :ret :i32 :args ((param :addr))
  "sceKeyboardSetProcessFocus" :ret :i32 :args ((focus :addr))
  "sceKeyboardSetProcessPrivilege" :ret :i32 :args ((privilege :u8)))

(defhle-todo "libSceLibcInternal"
  "#+5IOQncui3c" "#+RuThw5axA4" "#+Uuj++A+I14" "#+hjXHfvy1Mg" "#+i81FtUCarA"
  "#+uPwCGfmJHs" :ret :i32 :args ((self :addr) (state :addr) (first1 :addr) (last1 :addr) (mid1 :addr) (first2 :addr) (last2 :addr) (mid2 :addr))
  "#+yrOX7MgVlk" "#-+RKa3As0gE" "#-1G1iE3KyGI" "#-Bl9-SZ2noc" "#-amctzWbEtw" "#-m2YPwVCwJQ" "#-m7FIvSBbMM"
  "#-syPONaWjqw" "#0AeC+qCELEA" "#0F08WOP8G3s"
  "#0FKwlv9iH1c" :ret :i32 :args ((self :addr) (state :addr) (first1 :addr) (last1 :addr) (mid1 :addr) (first2 :addr) (last2 :addr) (mid2 :addr))
  "#0OjBJZd9VeM" "#0TADyPWrobI" "#0UPU3kvxWb0" "#0bGGr4zLE3w" "#0fkFA3za2N8" "#0il9qdo6fhs" "#0j1jspKbuFk"
  "#0jk9oqKd2Gw" "#0r8rbw2SFqk" "#0sHarDG9BY4" "#10VcrHqHAlw" "#13xzrgS8N4o" "#18rLbEV-NQs"
  "#1LvbNeZZJ-o" :ret :void :args ((self :addr) (locinfo :addr) (is-default :bool))
  "#1TaQLyPDJEY" "#1ZMchlkvNNQ" "#1dY2KJfkgMM" "#1eEXfeW6wrI"
  "#1eVdDzPtzD4" :ret :void :args ((self :addr) (references :usize))
  "#1gYJIrfHxkQ" "#1kIpmZX1jw8" "#1kvQkOSaaVo"
  "#1vo6qqqa9F4" "#20cUk0qX9zo" "#27Z-Cx1jbkU" "#2BmJdX269kI" "#2Lvc7KWtErs" "#2Olt9gqOauQ" "#2PoQu-K2qXk"
  "#2YCDWkuFEy8" "#2aSk2ruCP0E" "#2bfL3yIBi5k" "#2fxdcyt5tGs" "#2mb8FYgER+E"
  "#2w+4Mo2DPro" :ret :addr :args ((self :addr) (first :addr) (last :addr))
  "#3+VwUA8-QPI" :ret :addr :args ((result :addr) (self :addr))
  "#34mi8lteNTs" "#3M20pLo9Gdk" "#3cW6MrkCKt0" "#4+oswXtp7PQ" "#4GbIwW5u5us" "#4MHgRGOKOXY" "#4fPIrH+z+E4"
  "#4hiQK82QuLc" "#4rrOHCHAV1w" "#57mMrw0l-40" "#5BQIjX7Y5YU" "#5FoE+V3Aj0c" "#5L5Aft+9nZU" "#5afBJmEfUQI"
  "#5bQqdR3hTZw" "#5r801ZWiJJI" "#5sfbtNAdt-M" "#64180GwMVro" "#64pqofAwJEg" "#66AuqgLnsQE" "#6F1JfiING18"
  "#6JcY5RDA4jY" "#6NCOqr3cD74" "#6QU40olMkOM" "#6RGkooTERsE" "#6S8jzWWGcWo" "#6ZDv6ZusiFg" "#6aEkwkEOGRg"
  "#6b3KIjPD33k" "#6hV3y21d59k" "#6sAaleB7Zgk" "#6vYXzFD-mrk" "#6yplvTHbxpE" "#6zg3ziZ4Qis" "#7NQGsY7VY3c"
  "#7VPIYFpwU2A" "#7VRfkz22vPk" "#7ZmeGHyM6ew"
  "#7glioH0t9HM" :ret :addr :args ((self :addr) (first :addr) (last :addr))
  "#7lCihI18N9I" "#7oio2Gs1GNk" "#7ruwcMCJVGI" "#81uX7PzrtG8" "#84wIPnwBGiU" "#8NVUcufbklM" "#8PJ9qmklj2c"
  "#8pXCeme0FC4" "#94ZLp2+AOq0" "#95MaQlRbfC8" "#9G32u5RRYxE" "#9HILqEoh24E" "#9S960jA8tB0" "#9TfGnN6xq-U"
  "#9Vyfb-I-9xw" :ret :bool :args ((self :addr))
  "#9pPbNXw5N9E" "#A0PftWMfrhk" "#ABFE75lbcDc" "#AdYYKgtPlqg" "#AjkxQBlsOOY" "#AnE9WWbyWkM"
  "#Az3tTyAy380" :ret :f64 :args ((x :f64))
  "#BNZq-mRvDS8" "#BbJ4naWZeRw" "#BcbHFSrcg3Y" "#BloPUt1HCH0" "#BuxsERsopss" "#CClObiVHzDY"
  "#CDm+TUClE7E" :ret :void :args ((self :addr) (locinfo :addr) (references :usize) (is-default :bool))
  "#CKlZ-H-D1CE" "#CiD6-BPDZrA" "#CjzjU2nFUWw" "#Cp9ksNOeun8" "#D0lUMKU+ELI" "#Dc4ZMWmPMl8" "#EYZJsnX58DE"
  "#Ea+awuQ5Bm8" "#EeBQ7253LkE" "#ElKI+ReiehU" "#FOsY+JAyXow" "#Fg4w+h9wAMA" "#Fr7j8dMsy4s" "#G1zcPUEvY7U"
  "#G9LB1YD5-xc"
  "#GG6441JdYkA" :ret :i32 :args ()
  "#GGoH7e6SZSY" "#GGqIV4cjzzI" "#GLxD5v2uMHw" "#GS1AvxBwVgY" "#GSAXi4F1SlM" "#Gav1Xt1Ce+c" "#H+T2VJ91dds"
  "#H7-7Z3ixv-w" :ret :void :args ((pad :addr) (name-arg :addr) (attr-slot :addr) (thread :addr))
  "#HQbgeUdQyyw" "#HSkPyRyFFHQ" "#HeBwePMtuFs" "#Hg1im-rUeHc" "#HmcMLz3cPkM" "#HpAlvhNKb2Y" "#HpCeP12cuNY"
  "#I-e7Dxo087A" "#I2UzwkwwEPs" "#I5jcbATyIWo" "#IAEl1Ta7yVU" "#ImblNB7fVVU" "#IuFImJ5+kTk" "#J-0I2PtiZc4"
  "#JJ-mkOhdook" "#JOj6qfc4VLs"
  "#JWplGh2O0Rs" :ret :addr :args ((result :addr) (self :addr))
  "#JXzQGOtumdM" :ret :i8 :args ((self :addr))
  "#JsZjB3TnZ8A" "#K-5mtupQZ4g"
  "#KaZ3xf5c9Vc" "#Kbe+LHOer9o" "#KheIhkaSrlA" "#Krt-A7EnHHs" "#KwJ5V3D0v3A" "#Ky+C-qbKcX0"
  "#L2YaHYQdmHw" :ret :f32 :args ((x :f32))
  "#LAEVU8cBSh4" "#LDbKkgI-TZg" "#LLssoYjMOow" "#LxKs-IGDsFU" "#M0n7l76UVyE" "#MAalgQhejPc" "#MB1VCygerRU"
  "#MQJQCxbLfM0" "#MSSvHmcbs3g" "#MYCRRmc7cDA" "#Mniutm2JL2M"
  "#Mo6K-pUyNhI" :ret :i32 :args ((self :addr))
  "#MuACiCSA8-s" "#MwAySqTo+-M" "#N1VqUWz2OEI" "#N5nZ3wQw+Vc" "#NJtKruu9qOs"
  "#NQ81EZ7CL6w" :ret :bool :args ((self :addr))
  "#NdeDffcZ-30" "#NeiFvKblpZM" "#Nmezc1Lh7TQ" "#Nt6eyVKm+Z4" "#NtqD4Q0vUUI" "#OM0FnA7Tldk" "#OWO5cpNw3NA"
  "#OY5mqEBxP+8" "#Oeo9tUbzW7s" "#OypvNf3Uq3c" "#Ozk+Z6QnlTY" "#P0383AW3Y9A"
  "#PBbZjsL6nfc" :ret :void :args ((pad :addr) (name-arg :addr) (thread :addr))
  "#PJ2UDX9Tvwg" :ret :i32 :args ((self :addr) (state :addr) (first1 :addr) (last1 :addr) (mid1 :addr) (first2 :addr) (last2 :addr) (mid2 :addr))
  "#PJW+-O4pj6I" "#PSAw7g1DD24" "#PjH5dZGfQHQ" "#Q-8lQCGMj4g" "#Q0VsWTapQ4M"
  "#QGSIlqfIU2c" :ret :i8 :args ((self :addr))
  "#QJJ-4Dgm8YQ" "#QTgRx1NTp6o" "#QXJCcrXoqpU"
  "#QZ9YgTk+yrE" :ret :i32 :args ()
  "#QfPuSqhub7o" "#Qi5fpNt5+T0"
  "#R2QKo3hBLkw" "#R5nRbLQT3oI" "#RB3ratfpZDc" "#RNmYVYlZvv8" "#RP7ijkGGx50" "#RV6sGVpYa-o" "#Re3Lpk8mwEo"
  "#ReK9U6EUWuU" "#RnqlvEmvkdw" "#SYFNsz9K2rs" "#Sc0lXhQG5Ko" "#ShlQcYrzRF8" "#SlG1FN-y0N0" "#SmtBNDda5qU"
  "#So6gSmJMYDs" "#Sopthb9ztZI" "#StJaKYTRdUE" "#Suc8W0QPxjw" "#TDhjx3nyaoU"
  "#TEtyeXjcZ0w" :ret :void :args ((self :addr) (references :usize))
  "#TKYsv0jdvRw" "#TPq0HfoACeI" "#TRn3cMU4mjY"
  "#TuhGCIxgLvA" :ret :void :args ((self :addr))
  "#U4JP-R+-70c" "#UM6rGQxnEMg" "#UQPicLg8Sx8" "#Utj8Sh5L0jE" "#V2FICbvPa+s" "#V62E2Q8bJVY" "#V94pLruduLg"
  "#VHBnRBxBg5E" "#VKdXFE7ualw" "#VNaqectsZNs" "#VPcTGA-LwSo" "#VrWUXy1gqn8" "#VsJCpXqMPJU" "#W5k0jlyBpgM"
  "#WAPkmrXx2o8" "#WDKzMM-uuLE" "#WMw8eIs0kjM"
  "#WXOoCK+kqwY" :ret :i8 :args ((self :addr) (character :i8))
  "#WiUy3dEtCOQ" "#WkAsdy5CUAo" "#WoCt9o2SYHw"
  "#Wut42WAe7Rw" :ret :addr :args ((message :addr) (path1 :addr) (path2 :addr) (code :u8))
  "#X69UlAXF-Oc" "#X9D8WWSG3As" "#XAk7W3NcpTY" "#XD9FmX1mavU" "#XDm4jTtoEbo" "#XFh0C66aEms" "#XOgjMgZ3fjo"
  "#Xk7IZcfHDD8" "#XqbpfYmAZB4" "#XyJPhPqpzMw" "#Y3hBU5FYmhM" "#YGPopdkhujM" "#YXVCU6PdgZk" "#Yc2gZRtDeNQ"
  "#YsZuwZrJZlU" "#ZO3a6HfALTQ" "#Zbaaq-d70ms" "#Zn44KZgJtWY" "#Zxe-nQMgxHM" "#Zz-RfDtowlo" "#a6yvHMSqsV0"
  "#aC9OWBGjvxA" "#aD-iqbVlHmQ" "#aHDdLa7jA1U" "#aLYyS4Kx6rQ" "#aOK5ucXO-5g" "#b1LciG4lUUk" "#b2na0Dzd5j8"
  "#b9QSruV4nnc" "#bBGvmspg3Xs"
  "#bF2uVCqVhBY" :ret :usize :args ((facet :addr) (locale :addr))
  "#bGuDd3kWVKQ" :ret :i32 :args ()
  "#bTQcNwRc8hE" "#bWHwovVFfqc" "#bY9Y0J3GGbA" "#bZ+lKHGvOr8" "#bZ0oEGQUKO8" "#banNSumaAZ0" "#bhfgrK+MZdk"
  "#bleKr8lOLr8" "#bwVJf3kat9c" "#cG5hQhjFGog" "#cWaCDW+Dc9U" "#cXL+LN0lSwc" "#ckFrsyD2830"
  "#cnNz2ftNwEU" :ret :addr :args ((result :addr) (self :addr))
  "#d-MOtyu8GAk" "#d2u38zs4Pe8" "#dHs7ndrQBiI" "#dP5zwQ2Yc8g" "#dU8Q2yzFNQg" "#dXy+lFOiaQA" "#dep6W2Ix35s"
  "#djNkrJKTb6Q" "#dmHEVUqDYGw" "#dsJKehuajH4" "#dsQ5Xwhl9no" "#e3shgCIZxRc" "#eLB2+1+mVvg" "#eWMGI7B7Lyc"
  "#eZfFLyWCkvg" "#ej+44l1PjjY" "#entYnoIu+fc"
  "#eoW60zcLT8Q" :ret :i32 :args ((self :addr) (state :addr) (first1 :addr) (last1 :addr) (mid1 :addr) (first2 :addr) (last2 :addr) (mid2 :addr))
  "#f+1EaDVL5C4" "#f1ZGLUnQGgo"
  "#f9LVyN8Ky8g" :ret :i32 :args ()
  "#fFnht9SPed8" :ret :void :args ((self :addr))
  "#fIskTFX9p68"
  "#fXUuZEw7C24" :ret :addr :args ((result :addr) (self :addr))
  "#ffnhh0HcxJ4" "#fjHAU8OSaW8" "#fkFGlPdquqI" "#gOxGOQmSVU0" "#gRw4XrztJ4Q" "#gVTWlvyBSIc" "#gYlF567r3-A"
  "#goLVqD-eiIY" "#gozsp4urvq8" "#h+c9OSfCAEg" "#h-a7+0UuK7Q" "#hVQgfGhJz3U" "#hnGhTkIDFHg" "#i-7v8+UGglc"
  "#i180MNC9p4c" "#iCoD0EOIbTM" "#iHILAmwYRGY" "#iO5AOflrTaA" "#iQiT26+ZGnA" "#iTODM3uXS2s" "#iWNC2tkDgxw"
  "#iWtXRduTjHA" "#iZCHNahj++4" "#ig4VDIRc21Q" "#izmoTISVoF8" "#j9LU8GsuEGw" "#jFSmlgyyEUg" "#jIvWFH24Bjw"
  "#jZmLD-ASDto" "#jerxcj2Xnbg" "#jfr41GGp2jA" "#jyXTVnmlJD4" "#k8zgjeBmpVY" "#kAay0hfgDJs" "#kJmdxo4uM+8"
  "#kVvGL9aF5gg" "#ki5SQPsB4m4"
  "#klWxQ2nKAHY" :ret :i8 :args ((self :addr))
  "#krshE4JAE6M" "#kvqg376KsJo" "#kwp-0uidHpw" "#kxXCvcat1cM" "#kzWL2iOsv0E" "#l7OtvplI42U" "#lTTrDj5OIwQ"
  "#leSFwTZZuE4" "#lrQSsTRMMr4" "#lzK3uL1rWJY" "#m2lChTx-9tM" "#m4kEqv7eGVY"
  "#m6rjfL4aMcA" :ret :i32 :args ((self :addr) (state :addr) (first :addr) (last :addr) (count :usize))
  "#m6uU37-b27s" "#m7qAgircaZY" "#mAwXCpkWaYc" "#mDIHE-aaRaI" "#mU88GYCirhI" "#mbGmSOLXgN0" "#mdYczJb+bb0"
  "#mmq9OwwYx74"
  "#mnq3tbhCs34" :ret :i8 :args ((self :addr) (character :i8))
  "#my9ujasm6-0" "#mzRlAVX65hQ" "#n-3HFZvDwBw" "#n8onIBR4Qdk" "#n9-NJEULZ-0"
  "#nRf0VQ++OEw" :ret :addr :args ((result :addr) (self :addr))
  "#nWfZplDjbxQ" "#nbTAoMwiO38" "#nc6OsiDx630" "#nftirmo6hBg" "#nk+0yTWvoRE" "#nvSsAW7tcX8"
  "#o1Ez0fsXvhI" :ret :i32 :args ()
  "#oDtGxrzLXMU" "#oYMRgkQHoJM" "#oi3kpQPqpMY" "#olsoiZsezkk"
  "#oly3wSwEJ2A" :ret :void :args ((self :addr) (code :u8) (message :addr))
  "#ozLi0i4r6ds" :ret :addr :args ((result :addr) (self :addr))
  "#p8-44cVeO84" :ret :void :args ((self :addr))
  "#pDFe-IgbTPg" "#pMWnITHysPc" "#pN02FS5SPgg" "#pS-t9AJblSM" "#pSQz254t3ug" "#pyBabUesXN4" "#q05IXuNA2NE"
  "#qEob3o53s2M" :ret :void :args ((self :addr))
  "#qMXslRdZVj4" "#qkuA-unH7PU" "#r1W-NtOi6E8" "#rNYLEsL7M0k" "#rRmMX83UL1E" "#raRgiuQfvWk" "#rh7L-TliPoc"
  "#riBxNiKLvI0" "#rme+Po9yI5M" "#roztnFEs5Es" "#rrqNi95bhMs" "#rsS5cBMihAM" "#s1EM2NdPf0Y" "#s2zG12AYKTg"
  "#sTaUDDnGOpE" "#saSUnPWLq9E" "#sb2vivqtLS0" "#sqWytnhYdEg" "#t6egllDqQ2M" "#tCihLs4UJxQ" "#tJU-ttrsXsk"
  "#tPsGA6EzNKA" :ret :void :args ((self :addr))
  "#to7GggwECZU" "#uODuM76vS4U" "#uROsAczW6OU" "#uVOxy7dQTFc" "#uWZBRxLAvEg" "#uXj-oWD2334"
  "#uhnb6dnXOnc" :ret :void :args ((pad :addr) (name-arg :addr))
  "#uiRALKOdAZk" "#upwSZWmYwqE" "#uqLGWOX7-YE" "#vCLVhOcdQMY" "#vIJPARS8imE" "#vW-nnV62ea4" "#vbgCuYKySLI"
  "#vu0B+BGlol4" "#vvA7HtdtWnY"
  "#vwMx2NhWdLw" :ret :void :args ((self :addr))
  "#w9NzCYAjEpQ" "#w9fCz0pbHdw" "#wAcnCK2HCeI" "#wEU8oFtBXT8" "#wUCRGap1j0U"
  "#wUqJ0psUjDo" :ret :i32 :args ()
  "#wggIIjWSt-E" "#ww3UUl317Ng" "#xFva4yxsVW8" "#xLZr4GJRMLo" "#xXM1q-ayw2Y" "#xdHqQoggdfo" "#xiqd+QkuYXc"
  "#xvVR0CBPFAM" "#xy0MR+OOZI8" "#y1dYQsc67ys" "#yAobGI2Whrg" "#yDdbQr1oLOc"
  "#yIn4l8OO1zA" :ret :void :args ((self :addr) (name-arg :addr) (references :usize) (is-default :bool))
  "#yYIymfQGl2E" "#yc-vi84-2aE" "#z8GPiQwaAEY" "#zOPA5qnbW2U" "#zSehLdHI0FA" "#zTX7LL+w12Q" "#zWSNYg14Uag"
  "#zYHryd8vd0w" :ret :void :args ((self :addr))
  "#zb3436295XU" "#zkCx9c2QKBc" "#zomvAQ5RFdA" "#zpy7LnTL5p0" "#zugltxeIXM0"
  "#zv1EMhI7R1c" :ret :i8 :args ((self :addr))
  "CharNumGetBool" "CharNumGetPointer" "DeleteMoneyFacet" "DeleteNumGetFacet" "DeleteWideNumPutFacet"
  "DestroyMoneyFacet" "DestroyNumGetFacet" "DestroyWideNumPutFacet" "EmptyClose" "EmptyRead" "EmptySeek"
  "ReleaseMoneyFacet" "ReleaseNumGetFacet" "ReleaseWideNumPutFacet" "ResetStreamFormatFlags"
  "RetainMoneyFacet" "RetainNumGetFacet" "RetainWideNumPutFacet" "SetStreamBase" "SetStreamFormatFlags"
  "WideMoneyDoGetLongDouble" "WideMoneyDoGetString" "WideMoneyDoPutLongDouble" "WideMoneyDoPutString"
  "WideNumDoPutBool" "WideNumDoPutDouble" "WideNumDoPutLong" "WideNumDoPutLongDouble" "WideNumDoPutLongLong"
  "WideNumDoPutPointer" "WideNumDoPutUnsignedLong" "WideNumDoPutUnsignedLongLong" "_Atan"
  "_Atqexit" "_Atthreadexit" "_CStrftime" "_CStrxfrm"
  "_CWcsxfrm" "_Call_onceEx" "_Closreg" "_Daysto"
  "_Deletegloballocale" "_Do_call" "_Dtento" "_Erfc"
  "_FAtan" "_FDtento" "_FErfc" "_FHypot"
  "_FLogpoly" "_FPlsw" "_FPmsw" "_FPow" "_FQuad"
  "_FQuadph" "_FRint" "_FSincos" "_FTan"
  "_FTgamma" "_FXp_addh" "_FXp_addx" "_FXp_getw"
  "_FXp_invx" "_FXp_ldexpx" "_FXp_movx" "_FXp_mulh"
  "_FXp_mulx" "_FXp_setn" "_FXp_setw" "_FXp_sqrtx"
  "_FXp_subx" "_Fac_tidy" "_Fail_s" "_Fgpos"
  "_Fofind" "_Fofree" "_Fopen" "_Foprep" "_Frprep"
  "_Fspos" "_Fwprep" "_Genld" "_Gentime"
  "_Getcloc" "_Getctyptab" "_Getdst" "_Geterrno"
  "_Getfld" "_Getfloat" "_Getgloballocale" "_Getint"
  "_Getpcostate" "_Getpwcostate" "_Getpwctrtab" "_Getpwctytab"
  "_Getstr" "_Gettime" "_Getzone" "_Hypot"
  "_Isdst" "_LAtan" "_LDtento" "_LErfc" "_LHypot"
  "_LLogpoly" "_LPlsw" "_LPmsw" "_LPow" "_LQuad"
  "_LQuadph" "_LRint" "_LSincos" "_LTan"
  "_LTgamma" "_LXp_addh" "_LXp_addx" "_LXp_getw"
  "_LXp_invx" "_LXp_ldexpx" "_LXp_movx" "_LXp_mulh"
  "_LXp_mulx" "_LXp_setn" "_LXp_setw" "_LXp_sqrtx"
  "_LXp_subx" "_Ldtob" "_Litob" "_Lock_spin_lock"
  "_Locsum" "_Locterm" "_Locvar" "_Logpoly"
  "_Makeloc" "_Makestab" "_Makewct" "_Mbtowc"
  "_Mtxdst" "_Mtxinit" "_Mtxlock" "_Mtxunlock"
  "_Nnl" "_Plsw" "_Pmsw" "_Pow" "_Printf"
  "_Putfld" "_Putstr" "_Puttxt" "_Quad" "_Quadph"
  "_Readloc" "_Restore_state" "_Rint" "_Save_state"
  "_Scanf" "_Setgloballocale" "_Sincos" "_Skip"
  "_Stoflt" "_Stoxflt" "_Strcollx" "_Strerror"
  "_Strxfrmx" "_Tan" "_Tgamma" "_Ttotm" "_Tzoff"
  "_Unlock_spin_lock" "_WFrprep" "_WFwprep" "_WGenld"
  "_WGetfld" "_WGetfloat" "_WGetint" "_WGetstr"
  "_WLdtob" "_WLitob" "_WPrintf" "_WPutfld"
  "_WPutstr" "_WPuttxt" "_WScanf" "_WStodx"
  "_WStoflt" "_WStofx" "_WStoldx" "_WStoxflt"
  "_Wcscollx" "_Wcsftime" "_Wcsxfrmx" "_Wctomb"
  "_Xp_addh" "_Xp_addx" "_Xp_getw" "_Xp_invx"
  "_Xp_ldexpx" "_Xp_movx" "_Xp_mulh" "_Xp_mulx"
  "_Xp_setn" "_Xp_setw" "_Xp_sqrtx" "_Xp_subx"
  "_ZN6Dinkum7threads10lock_errorD0Ev" "_ZN6Dinkum7threads10lock_errorD1Ev"
  "_ZN6Dinkum7threads17_Throw_lock_errorEv"
  "_ZN6Dinkum7threads21_Throw_resource_errorEv"
  "_ZN6Dinkum7threads21thread_resource_errorD0Ev"
  "_ZN6Dinkum7threads21thread_resource_errorD1Ev"
  "_ZNKSbIwSt11char_traitsIwESaIwEE5_XlenEv"
  "_ZNKSbIwSt11char_traitsIwESaIwEE5_XranEv" "_ZNKSs5_XlenEv"
  "_ZNKSs5_XranEv" "_ZNKSt13bad_exception8_DoraiseEv"
  "_ZNKSt19istreambuf_iteratorIcSt11char_traitsIcEE5equalERKS2_"
  "_ZNKSt5ctypeIwE10do_tolowerEPwPKw" "_ZNKSt5ctypeIwE10do_tolowerEw"
  "_ZNKSt5ctypeIwE8do_widenEPKcS2_Pw" "_ZNKSt5ctypeIwE8do_widenEc"
  "_ZNKSt5ctypeIwE9do_narrowEPKwS2_cPc" "_ZNKSt5ctypeIwE9do_narrowEwc"
  "_ZNKSt7_MpunctIcE11do_groupingEv" "_ZNKSt7_MpunctIcE13do_neg_formatEv"
  "_ZNKSt7_MpunctIcE13do_pos_formatEv" "_ZNKSt7_MpunctIcE14do_curr_symbolEv"
  "_ZNKSt7_MpunctIcE14do_frac_digitsEv" "_ZNKSt7_MpunctIcE16do_decimal_pointEv"
  "_ZNKSt7_MpunctIcE16do_negative_signEv" "_ZNKSt7_MpunctIcE16do_positive_signEv"
  "_ZNKSt7_MpunctIcE16do_thousands_sepEv" "_ZNKSt7_MpunctIwE11do_groupingEv"
  "_ZNKSt7_MpunctIwE13do_neg_formatEv" "_ZNKSt7_MpunctIwE13do_pos_formatEv"
  "_ZNKSt7_MpunctIwE14do_curr_symbolEv" "_ZNKSt7_MpunctIwE14do_frac_digitsEv"
  "_ZNKSt7_MpunctIwE16do_decimal_pointEv" "_ZNKSt7_MpunctIwE16do_negative_signEv"
  "_ZNKSt7_MpunctIwE16do_positive_signEv" "_ZNKSt7_MpunctIwE16do_thousands_sepEv"
  "_ZNKSt7codecvtIDic9_MbstatetE10do_unshiftERS0_PcS3_RS3_"
  "_ZNKSt7codecvtIDic9_MbstatetE11do_encodingEv"
  "_ZNKSt7codecvtIDic9_MbstatetE13do_max_lengthEv"
  "_ZNKSt7codecvtIDsc9_MbstatetE10do_unshiftERS0_PcS3_RS3_"
  "_ZNKSt7codecvtIDsc9_MbstatetE13do_max_lengthEv"
  "_ZNKSt7codecvtIDsc9_MbstatetE9do_lengthERS0_PKcS4_m"
  "_ZNKSt7codecvtIcc9_MbstatetE10do_unshiftERS0_PcS3_RS3_"
  "_ZNKSt7codecvtIcc9_MbstatetE16do_always_noconvEv"
  "_ZNKSt7codecvtIcc9_MbstatetE2inERS0_PKcS4_RS4_PcS6_RS6_"
  "_ZNKSt7codecvtIcc9_MbstatetE3outERS0_PKcS4_RS4_PcS6_RS6_"
  "_ZNKSt7codecvtIcc9_MbstatetE5do_inERS0_PKcS4_RS4_PcS6_RS6_"
  "_ZNKSt7codecvtIcc9_MbstatetE6do_outERS0_PKcS4_RS4_PcS6_RS6_"
  "_ZNKSt7codecvtIcc9_MbstatetE6lengthERS0_PKcS4_m"
  "_ZNKSt7codecvtIcc9_MbstatetE7unshiftERS0_PcS3_RS3_"
  "_ZNKSt7num_getIcSt19istreambuf_iteratorIcSt11char_traitsIcEEE6do_getES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateERd"
  "_ZNKSt7num_getIcSt19istreambuf_iteratorIcSt11char_traitsIcEEE6do_getES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateERe"
  "_ZNKSt7num_getIcSt19istreambuf_iteratorIcSt11char_traitsIcEEE6do_getES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateERf"
  "_ZNKSt7num_getIcSt19istreambuf_iteratorIcSt11char_traitsIcEEE6do_getES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateERj"
  "_ZNKSt7num_getIcSt19istreambuf_iteratorIcSt11char_traitsIcEEE6do_getES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateERl"
  "_ZNKSt7num_getIcSt19istreambuf_iteratorIcSt11char_traitsIcEEE6do_getES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateERm"
  "_ZNKSt7num_getIcSt19istreambuf_iteratorIcSt11char_traitsIcEEE6do_getES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateERt"
  "_ZNKSt7num_getIcSt19istreambuf_iteratorIcSt11char_traitsIcEEE6do_getES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateERx"
  "_ZNKSt7num_getIcSt19istreambuf_iteratorIcSt11char_traitsIcEEE6do_getES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateERy"
  "_ZNKSt7num_getIcSt19istreambuf_iteratorIcSt11char_traitsIcEEE8_GetffldEPcRS3_S6_RSt8ios_basePi"
  "_ZNKSt7num_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE6do_getES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateERd"
  "_ZNKSt7num_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE6do_getES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateERe"
  "_ZNKSt7num_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE6do_getES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateERf"
  "_ZNKSt7num_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE6do_getES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateERj"
  "_ZNKSt7num_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE6do_getES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateERl"
  "_ZNKSt7num_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE6do_getES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateERm"
  "_ZNKSt7num_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE6do_getES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateERt"
  "_ZNKSt7num_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE6do_getES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateERx"
  "_ZNKSt7num_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE6do_getES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateERy"
  "_ZNKSt7num_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE8_GetffldEPcRS3_S6_RSt8ios_basePi"
  "_ZNKSt7num_putIcSt19ostreambuf_iteratorIcSt11char_traitsIcEEE5_FfmtEPccNSt5_IosbIiE9_FmtflagsE"
  "_ZNKSt7num_putIcSt19ostreambuf_iteratorIcSt11char_traitsIcEEE5_FputES3_RSt8ios_basecPKcm"
  "_ZNKSt7num_putIcSt19ostreambuf_iteratorIcSt11char_traitsIcEEE5_FputES3_RSt8ios_basecPKcmmmm"
  "_ZNKSt7num_putIcSt19ostreambuf_iteratorIcSt11char_traitsIcEEE5_IfmtEPcPKcNSt5_IosbIiE9_FmtflagsE"
  "_ZNKSt7num_putIcSt19ostreambuf_iteratorIcSt11char_traitsIcEEE5_IputES3_RSt8ios_basecPcm"
  "_ZNKSt7num_putIcSt19ostreambuf_iteratorIcSt11char_traitsIcEEE6do_putES3_RSt8ios_basecPKv"
  "_ZNKSt7num_putIcSt19ostreambuf_iteratorIcSt11char_traitsIcEEE6do_putES3_RSt8ios_basecb"
  "_ZNKSt7num_putIcSt19ostreambuf_iteratorIcSt11char_traitsIcEEE6do_putES3_RSt8ios_basecd"
  "_ZNKSt7num_putIcSt19ostreambuf_iteratorIcSt11char_traitsIcEEE6do_putES3_RSt8ios_basece"
  "_ZNKSt7num_putIcSt19ostreambuf_iteratorIcSt11char_traitsIcEEE6do_putES3_RSt8ios_basecl"
  "_ZNKSt7num_putIcSt19ostreambuf_iteratorIcSt11char_traitsIcEEE6do_putES3_RSt8ios_basecm"
  "_ZNKSt7num_putIcSt19ostreambuf_iteratorIcSt11char_traitsIcEEE6do_putES3_RSt8ios_basecx"
  "_ZNKSt7num_putIcSt19ostreambuf_iteratorIcSt11char_traitsIcEEE6do_putES3_RSt8ios_basecy"
  "_ZNKSt7num_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE3putES3_RSt8ios_basewPKv"
  "_ZNKSt7num_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE3putES3_RSt8ios_basewb"
  "_ZNKSt7num_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE3putES3_RSt8ios_basewd"
  "_ZNKSt7num_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE3putES3_RSt8ios_basewe"
  "_ZNKSt7num_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE3putES3_RSt8ios_basewl"
  "_ZNKSt7num_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE3putES3_RSt8ios_basewm"
  "_ZNKSt7num_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE3putES3_RSt8ios_basewx"
  "_ZNKSt7num_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE3putES3_RSt8ios_basewy"
  "_ZNKSt7num_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE4_PutES3_PKwm"
  "_ZNKSt7num_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE4_RepES3_wm"
  "_ZNKSt7num_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE5_FfmtEPccNSt5_IosbIiE9_FmtflagsE"
  "_ZNKSt7num_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE5_FputES3_RSt8ios_basewPKcm"
  "_ZNKSt7num_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE5_FputES3_RSt8ios_basewPKcmmmm"
  "_ZNKSt7num_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE5_IfmtEPcPKcNSt5_IosbIiE9_FmtflagsE"
  "_ZNKSt7num_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE5_IputES3_RSt8ios_basewPcm"
  "_ZNKSt7num_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE6do_putES3_RSt8ios_basewPKv"
  "_ZNKSt7num_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE6do_putES3_RSt8ios_basewb"
  "_ZNKSt7num_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE6do_putES3_RSt8ios_basewd"
  "_ZNKSt7num_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE6do_putES3_RSt8ios_basewe"
  "_ZNKSt7num_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE6do_putES3_RSt8ios_basewl"
  "_ZNKSt7num_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE6do_putES3_RSt8ios_basewm"
  "_ZNKSt7num_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE6do_putES3_RSt8ios_basewx"
  "_ZNKSt7num_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE6do_putES3_RSt8ios_basewy"
  "_ZNKSt8messagesIcE3getEiiiRKSs" "_ZNKSt8messagesIcE4openERKSsRKSt6locale"
  "_ZNKSt8time_getIcSt19istreambuf_iteratorIcSt11char_traitsIcEEE11do_get_dateES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateEP2tm"
  "_ZNKSt8time_getIcSt19istreambuf_iteratorIcSt11char_traitsIcEEE11do_get_timeES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateEP2tm"
  "_ZNKSt8time_getIcSt19istreambuf_iteratorIcSt11char_traitsIcEEE11do_get_yearES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateEP2tm"
  "_ZNKSt8time_getIcSt19istreambuf_iteratorIcSt11char_traitsIcEEE13do_date_orderEv"
  "_ZNKSt8time_getIcSt19istreambuf_iteratorIcSt11char_traitsIcEEE14do_get_weekdayES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateEP2tm"
  "_ZNKSt8time_getIcSt19istreambuf_iteratorIcSt11char_traitsIcEEE16do_get_monthnameES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateEP2tm"
  "_ZNKSt8time_getIcSt19istreambuf_iteratorIcSt11char_traitsIcEEE6do_getES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateEP2tmcc"
  "_ZNKSt8time_getIcSt19istreambuf_iteratorIcSt11char_traitsIcEEE7_GetfmtES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateEP2tmPKc"
  "_ZNKSt8time_getIcSt19istreambuf_iteratorIcSt11char_traitsIcEEE7_GetintERS3_S5_iiRiRKSt5ctypeIcE"
  "_ZNKSt8time_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE11do_get_dateES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateEP2tm"
  "_ZNKSt8time_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE11do_get_timeES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateEP2tm"
  "_ZNKSt8time_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE11do_get_yearES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateEP2tm"
  "_ZNKSt8time_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE13do_date_orderEv"
  "_ZNKSt8time_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE14do_get_weekdayES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateEP2tm"
  "_ZNKSt8time_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE16do_get_monthnameES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateEP2tm"
  "_ZNKSt8time_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE3getES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateEP2tmPKwSE_"
  "_ZNKSt8time_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE6do_getES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateEP2tmcc"
  "_ZNKSt8time_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE7_GetfmtES3_S3_RSt8ios_baseRNSt5_IosbIiE8_IostateEP2tmPKc"
  "_ZNKSt8time_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE7_GetintERS3_S5_iiRiRKSt5ctypeIwE"
  "_ZNKSt9money_getIcSt19istreambuf_iteratorIcSt11char_traitsIcEEE3getES3_S3_bRSt8ios_baseRNSt5_IosbIiE8_IostateERe"
  "_ZNKSt9money_getIcSt19istreambuf_iteratorIcSt11char_traitsIcEEE6do_getES3_S3_bRSt8ios_baseRNSt5_IosbIiE8_IostateERSs"
  "_ZNKSt9money_getIcSt19istreambuf_iteratorIcSt11char_traitsIcEEE6do_getES3_S3_bRSt8ios_baseRNSt5_IosbIiE8_IostateERe"
  "_ZNKSt9money_getIcSt19istreambuf_iteratorIcSt11char_traitsIcEEE8_GetmfldERS3_S5_bRSt8ios_basePc"
  "_ZNKSt9money_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE3getES3_S3_bRSt8ios_baseRNSt5_IosbIiE8_IostateERSbIwS2_SaIwEE"
  "_ZNKSt9money_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE3getES3_S3_bRSt8ios_baseRNSt5_IosbIiE8_IostateERe"
  "_ZNKSt9money_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE6do_getES3_S3_bRSt8ios_baseRNSt5_IosbIiE8_IostateERSbIwS2_SaIwEE"
  "_ZNKSt9money_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE6do_getES3_S3_bRSt8ios_baseRNSt5_IosbIiE8_IostateERe"
  "_ZNKSt9money_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE8_GetmfldERS3_S5_bRSt8ios_basePw"
  "_ZNKSt9money_putIcSt19ostreambuf_iteratorIcSt11char_traitsIcEEE3putES3_bRSt8ios_basecRKSs"
  "_ZNKSt9money_putIcSt19ostreambuf_iteratorIcSt11char_traitsIcEEE3putES3_bRSt8ios_basece"
  "_ZNKSt9money_putIcSt19ostreambuf_iteratorIcSt11char_traitsIcEEE6do_putES3_bRSt8ios_basecRKSs"
  "_ZNKSt9money_putIcSt19ostreambuf_iteratorIcSt11char_traitsIcEEE6do_putES3_bRSt8ios_basece"
  "_ZNKSt9money_putIcSt19ostreambuf_iteratorIcSt11char_traitsIcEEE8_PutmfldES3_bRSt8ios_basecbSsc"
  "_ZNKSt9money_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE3putES3_bRSt8ios_basewRKSbIwS2_SaIwEE"
  "_ZNKSt9money_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE3putES3_bRSt8ios_basewe"
  "_ZNKSt9money_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE6do_putES3_bRSt8ios_basewRKSbIwS2_SaIwEE"
  "_ZNKSt9money_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE6do_putES3_bRSt8ios_basewe"
  "_ZNKSt9money_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE8_PutmfldES3_bRSt8ios_basewbSbIwS2_SaIwEEw"
  "_ZNSbIwSt11char_traitsIwESaIwEE5_CopyEmm"
  "_ZNSbIwSt11char_traitsIwESaIwEE5eraseEmm"
  "_ZNSbIwSt11char_traitsIwESaIwEE6appendERKS2_mm"
  "_ZNSbIwSt11char_traitsIwESaIwEE6appendEmw"
  "_ZNSbIwSt11char_traitsIwESaIwEE6assignEPKwm"
  "_ZNSbIwSt11char_traitsIwESaIwEE6assignERKS2_mm"
  "_ZNSbIwSt11char_traitsIwESaIwEE6assignEmw"
  "_ZNSbIwSt11char_traitsIwESaIwEE6insertEmmw" "_ZNSs5eraseEmm"
  "_ZNSs6appendERKSsmm" "_ZNSs6appendEmc" "_ZNSs6assignEPKcm"
  "_ZNSs6assignERKSsmm" "_ZNSs6assignEmc" "_ZNSs6insertEmmc"
  "_ZNSt10filesystem10_Close_dirEPv" "_ZNSt10filesystem10_Copy_fileEPKcS1_"
  "_ZNSt10filesystem10_File_sizeEPKcPi" "_ZNSt10filesystem10_File_sizeEPKc"
  "_ZNSt10filesystem11_Remove_dirEPKc" "_ZNSt10filesystem12_Current_getERA260_c"
  "_ZNSt10filesystem12_Current_setEPKc" "_ZNSt10filesystem13_Current_set2EPKc"
  "_ZNSt10filesystem16_Last_write_timeEPKcPlS2_"
  "_ZNSt10filesystem16_Last_write_timeEPKc"
  "_ZNSt10filesystem20_Set_last_write_timeEPKcl"
  "_ZNSt10filesystem5_StatEPKcPNS_5permsEPi" "_ZNSt10filesystem5_StatEPKcPNS_5permsE"
  "_ZNSt10filesystem6_ChmodEPKcNS_5permsE" "_ZNSt10filesystem6_LstatEPKcPNS_5permsEPi"
  "_ZNSt10filesystem6_LstatEPKcPNS_5permsE" "_ZNSt10filesystem7_RenameEPKcS1_"
  "_ZNSt10filesystem7_ResizeEPKcm" "_ZNSt10filesystem7_UnlinkEPKc"
  "_ZNSt10filesystem8_StatvfsEPKcRNS_10space_infoE"
  "_ZNSt10filesystem9_Make_dirEPKcS1_"
  "_ZNSt10filesystem9_Open_dirERA260_cPKcRiRNS_9file_typeE"
  "_ZNSt10filesystem9_Read_dirERA260_cPvRNS_9file_typeE"
  "_ZNSt10moneypunctIcLb0EEC1ERKSt8_Locinfomb" "_ZNSt10moneypunctIcLb0EEC1Em"
  "_ZNSt10moneypunctIcLb0EEC2EPKcm" "_ZNSt10moneypunctIcLb0EEC2ERKSt8_Locinfomb"
  "_ZNSt10moneypunctIcLb0EEC2Em" "_ZNSt10moneypunctIcLb0EED0Ev"
  "_ZNSt10moneypunctIcLb1EEC2EPKcm" "_ZNSt10moneypunctIcLb1EEC2ERKSt8_Locinfomb"
  "_ZNSt10moneypunctIcLb1EEC2Em" "_ZNSt10moneypunctIcLb1EED0Ev"
  "_ZNSt10moneypunctIcLb1EED1Ev" "_ZNSt10moneypunctIcLb1EED2Ev"
  "_ZNSt10moneypunctIwLb0EEC1EPKcm" "_ZNSt10moneypunctIwLb0EEC1Em"
  "_ZNSt10moneypunctIwLb1EEC2ERKSt8_Locinfomb" "_ZNSt10moneypunctIwLb1EED0Ev"
  "_ZNSt13bad_exceptionD0Ev" "_ZNSt13basic_filebufIcSt11char_traitsIcEE5_LockEv"
  "_ZNSt13basic_filebufIcSt11char_traitsIcEE5imbueERKSt6locale"
  "_ZNSt13basic_filebufIcSt11char_traitsIcEE7_UnlockEv"
  "_ZNSt13basic_filebufIcSt11char_traitsIcEE9_EndwriteEv"
  "_ZNSt13basic_filebufIcSt11char_traitsIcEE9underflowEv"
  "_ZNSt13basic_filebufIwSt11char_traitsIwEE4syncEv"
  "_ZNSt13basic_filebufIwSt11char_traitsIwEE5_LockEv"
  "_ZNSt13basic_filebufIwSt11char_traitsIwEE5imbueERKSt6locale"
  "_ZNSt13basic_filebufIwSt11char_traitsIwEE5uflowEv"
  "_ZNSt13basic_filebufIwSt11char_traitsIwEE7_UnlockEv"
  "_ZNSt13basic_filebufIwSt11char_traitsIwEE7seekoffElNSt5_IosbIiE8_SeekdirENS4_9_OpenmodeE"
  "_ZNSt13basic_filebufIwSt11char_traitsIwEE9_EndwriteEv"
  "_ZNSt13basic_filebufIwSt11char_traitsIwEE9underflowEv"
  "_ZNSt13basic_filebufIwSt11char_traitsIwEED1Ev"
  "_ZNSt15basic_streambufIcSt11char_traitsIcEE6xsgetnEPci"
  "_ZNSt15basic_streambufIcSt11char_traitsIcEE6xsputnEPKci"
  "_ZNSt15basic_streambufIwSt11char_traitsIwEE6xsgetnEPwi"
  "_ZNSt15basic_streambufIwSt11char_traitsIwEE6xsputnEPKwi"
  "_ZNSt16nested_exceptionD0Ev" "_ZNSt16nested_exceptionD1Ev"
  "_ZNSt16nested_exceptionD2Ev" "_ZNSt18bad_variant_accessD0Ev"
  "_ZNSt18bad_variant_accessD1Ev" "_ZNSt22_Future_error_categoryD1Ev"
  "_ZNSt23_Generic_error_categoryD0Ev" "_ZNSt24_Iostream_error_categoryD0Ev"
  "_ZNSt6_Mutex5_LockEv" "_ZNSt6_Mutex7_UnlockEv" "_ZNSt6_MutexC1Ev"
  "_ZNSt6_MutexC2Ev" "_ZNSt6_MutexD1Ev" "_ZNSt6_MutexD2Ev"
  "_ZNSt6_WinitD1Ev" "_ZNSt6_WinitD2Ev" "_ZNSt6locale5facet7_DecrefEv"
  "_ZNSt6locale5facet7_IncrefEv" "_ZNSt6locale6globalERKS_"
  "_ZNSt6locale7_LocimpC2Eb" "_ZNSt7_MpunctIcED0Ev"
  "_ZNSt7_MpunctIwEC2Emb" "_ZNSt7_MpunctIwED0Ev"
  "_ZNSt7codecvtIcc9_MbstatetEC1ERKSt8_Locinfom" "_ZNSt7codecvtIcc9_MbstatetEC1Em"
  "_ZNSt7codecvtIcc9_MbstatetEC2ERKSt8_Locinfom" "_ZNSt7codecvtIcc9_MbstatetEC2Em"
  "_ZNSt7codecvtIcc9_MbstatetED0Ev" "_ZNSt7codecvtIwc9_MbstatetED0Ev"
  "_ZNSt7collateIcEC1EPKcm" "_ZNSt7collateIcEC1ERKSt8_Locinfom"
  "_ZNSt7collateIcEC1Em" "_ZNSt7collateIcEC2EPKcm"
  "_ZNSt7collateIcEC2ERKSt8_Locinfom" "_ZNSt7collateIcEC2Em"
  "_ZNSt7collateIcED0Ev"
  "_ZNSt7num_getIcSt19istreambuf_iteratorIcSt11char_traitsIcEEE7_GetcatEPPKNSt6locale5facetEPKS5_"
  "_ZNSt7num_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE7_GetcatEPPKNSt6locale5facetEPKS5_"
  "_ZNSt7num_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEEC2ERKSt8_Locinfom"
  "_ZNSt8_LocinfoC1EiPKc" "_ZNSt8__sce_v215_Thrd_sleep_forEm"
  "_ZNSt8__sce_v236_Mtx_init_with_default_name_overrideEPP13pthread_mutexiPKc"
  "_ZNSt8ios_base4InitD2Ev" "_ZNSt8messagesIcE7_GetcatEPPKNSt6locale5facetEPKS1_"
  "_ZNSt8messagesIcEC1EPKcm" "_ZNSt8messagesIcEC1ERKSt8_Locinfom"
  "_ZNSt8messagesIcEC1Em" "_ZNSt8messagesIcEC2EPKcm"
  "_ZNSt8messagesIcEC2ERKSt8_Locinfom" "_ZNSt8messagesIcEC2Em"
  "_ZNSt8messagesIcED0Ev" "_ZNSt8messagesIwE7_GetcatEPPKNSt6locale5facetEPKS1_"
  "_ZNSt8messagesIwEC1EPKcm" "_ZNSt8messagesIwEC1ERKSt8_Locinfom"
  "_ZNSt8messagesIwEC1Em" "_ZNSt8messagesIwEC2EPKcm"
  "_ZNSt8messagesIwEC2ERKSt8_Locinfom" "_ZNSt8messagesIwEC2Em"
  "_ZNSt8messagesIwED0Ev" "_ZNSt8numpunctIcEC1EPKcmb"
  "_ZNSt8numpunctIcEC2ERKSt8_Locinfomb" "_ZNSt8numpunctIcED0Ev"
  "_ZNSt8time_getIcSt19istreambuf_iteratorIcSt11char_traitsIcEEED2Ev"
  "_ZNSt8time_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE7_GetcatEPPKNSt6locale5facetEPKS5_"
  "_ZNSt8time_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEEC1EPKcm"
  "_ZNSt8time_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEEC1ERKSt8_Locinfom"
  "_ZNSt8time_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEEC1Em"
  "_ZNSt8time_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEEC2EPKcm"
  "_ZNSt8time_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEEC2ERKSt8_Locinfom"
  "_ZNSt8time_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEEC2Em"
  "_ZNSt8time_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEED0Ev"
  "_ZNSt8time_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEED2Ev"
  "_ZNSt8time_putIcSt19ostreambuf_iteratorIcSt11char_traitsIcEEE5_InitERKSt8_Locinfo"
  "_ZNSt8time_putIcSt19ostreambuf_iteratorIcSt11char_traitsIcEEEC1ERKSt8_Locinfom"
  "_ZNSt8time_putIcSt19ostreambuf_iteratorIcSt11char_traitsIcEEEC1Em"
  "_ZNSt8time_putIcSt19ostreambuf_iteratorIcSt11char_traitsIcEEEC2Em"
  "_ZNSt8time_putIcSt19ostreambuf_iteratorIcSt11char_traitsIcEEED0Ev"
  "_ZNSt8time_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE5_InitERKSt8_Locinfo"
  "_ZNSt8time_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEEC1Em"
  "_ZNSt8time_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEEC2Em"
  "_ZNSt9exception18_Set_raise_handlerEPFvRKS_E"
  "_ZNSt9money_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEE7_GetcatEPPKNSt6locale5facetEPKS5_"
  "_ZNSt9money_getIwSt19istreambuf_iteratorIwSt11char_traitsIwEEEC2Em"
  "_ZNSt9money_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEE4_PutES3_St22_String_const_iteratorISt11_String_valISt13_Simple_typesIwEEEm"
  "_ZNSt9money_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEEC2ERKSt8_Locinfom"
  "_ZNSt9money_putIwSt19ostreambuf_iteratorIwSt11char_traitsIwEEED0Ev"
  "_ZSt10_GetloctxtIcSt19istreambuf_iteratorIcSt11char_traitsIcEEEiRT0_S5_mPKT_"
  "_ZSt10_GetloctxtIcSt19istreambuf_iteratorIwSt11char_traitsIwEEEiRT0_S5_mPKT_"
  "_ZSt10_GetloctxtIwSt19istreambuf_iteratorIwSt11char_traitsIwEEEiRT0_S5_mPKT_"
  "_ZSt10unexpectedv" "_ZSt11setiosflagsNSt5_IosbIiE9_FmtflagsE"
  "_ZSt14get_unexpectedv" "_ZSt14set_unexpectedPFvvE"
  "_ZSt22_Get_future_error_whati" "_ZSt7_FiopenPKwNSt5_IosbIiE9_OpenmodeEi"
  "_ZSt8_XLgammad" "_ZSt8_XLgammae" "_ZSt8_XLgammaf"
  "_ZSt9_LStrcollIcEiPKT_S2_S2_S2_PKSt8_Collvec" "__atomic_compare_exchange_n"
  "__atomic_exchange_n" "__atomic_load_n" "__atomic_store_n" "__fflush" "__inet_lnaof" "__inet_makeaddr"
  "__inet_netof" "__inet_network" "__inet_ntoa_r"
  "__kernel_rem_pio2" "__longjmp" "__opendir2"
  "__std_atomic_notify_multi_direct" "__std_atomic_wait_get_deadline"
  "__std_atomic_wait_get_remaining_timeout" "__std_bitset_to_string_1"
  "__std_bitset_to_string_2" "__std_init_once_begin_initialize_clr"
  "__std_init_once_complete_clr" "__std_init_once_link_alternate_names_and_abort"
  "__std_max_1i" "__std_max_1u" "__std_max_2i" "__std_max_2u"
  "__std_max_d" "__std_max_element_d" "__std_max_element_f"
  "__std_max_f" "__std_min_1i" "__std_min_1u" "__std_min_2i"
  "__std_min_2u" "__std_min_d" "__std_min_element_d"
  "__std_min_element_f" "__std_min_f" "__std_minmax_1i"
  "__std_minmax_1u" "__std_minmax_2i" "__std_minmax_2u"
  "__std_minmax_4i" "__std_minmax_4u" "__std_minmax_8i"
  "__std_minmax_8u" "__std_minmax_d" "__std_minmax_element_d"
  "__std_minmax_element_f" "__std_minmax_f" "__truncdfhf2"
  "__vfprintf" "_err" "_getprogname" "_readdir_unlocked"
  "_reclaim_telldir" "_sceLibcInternalForceTlsDestructor" "_seekdir"
  "_warn" "alarm" "err" "err_set_exit"
  "err_set_file" "errc" "errx" "ether_aton"
  "ether_ntoa" "fdopendir" "fstatvfs" "getbsize"
  "getopt_long" "getopt_long_only" "getopt" "getprogname"
  "inet_addr" "inet_aton" "inet_lnaof" "inet_makeaddr"
  "inet_neta" "inet_netof" "inet_network" "inet_ntoa"
  "inet_ntoa_r" "makecontext" "malloc_check_memory_bounds"
  "posix_spawn_file_actions_addclose" "posix_spawn_file_actions_adddup2"
  "posix_spawn_file_actions_addopen" "posix_spawn_file_actions_destroy"
  "posix_spawn_file_actions_init" "posix_spawn" "posix_spawnattr_destroy"
  "posix_spawnattr_getflags" "posix_spawnattr_getpgroup"
  "posix_spawnattr_getschedparam" "posix_spawnattr_getschedpolicy"
  "posix_spawnattr_getsigdefault" "posix_spawnattr_getsigmask"
  "posix_spawnattr_init" "posix_spawnattr_setflags"
  "posix_spawnattr_setpgroup" "posix_spawnattr_setschedparam"
  "posix_spawnattr_setschedpolicy" "posix_spawnattr_setsigdefault"
  "posix_spawnattr_setsigmask" "posix_spawnp" "psignal"
  "sceLibcHeapGetAddressRanges" :ret :i32 :args ()
  "sceLibcHeapMutexCalloc" :ret :i32 :args ()
  "sceLibcHeapMutexFree" :ret :i32 :args ()
  "sceLibcHeapSetAddressRangeCallback" :ret :i32 :args ()
  "sceLibcHeapSetTraceMarker" :ret :i32 :args ()
  "sceLibcHeapUnsetTraceMarker" :ret :i32 :args ()
  "sceLibcInternalMemoryGetWakeAddr" "sceLibcInternalMemoryMutexEnable"
  "sceLibcInternalPrimitiveMallocStatsFast" "sceLibcInternalPrimitiveMallocStats"
  "sceLibcInternalSetMallocCallback" :ret :i32 :args ()
  "sceLibcMspaceSetMallocCallback" :ret :i32 :args ()
  "sceLibcPafMspaceCheckMemoryBounds" :ret :i32 :args ()
  "sceLibcPafMspaceGetFooterValue"
  "sceLibcPafMspaceReportMemoryBlocks" :ret :i32 :args ()
  "sceLibcPafMspaceTrim" :ret :i32 :args ()
  "setprogname" "sigblock" "siginterrupt" "signalcontext"
  "sigsetmask" "sigvec" "statvfs" "utime" "verr"
  "verrc" "verrx" "vwarn" "vwarnc" "vwarnx"
  "warn" "warnc" "warnx")

(defhle-todo "libSceM4aacEnc"
  "#dyjd6gEaAXw" :ret :i32 :args ((context :addr) (value :addr))
  "sceM4aacEncClearContext" :ret :i32 :args ((m4aac-enc-handle :i32))
  "sceM4aacEncClearContextEx" :ret :i32 :args ((context :addr))
  "sceM4aacEncCreateEncoder" :ret :i32 :args ((channels :i32) (sampling-rate :i32) (bit-rate :i32) (input-format :i32) (output-format :i32) (p-internal-error :addr))
  "sceM4aacEncCreateEncoderEx" :ret :i32 :args ((context :addr) (channels :i32) (sampling-rate :i32) (bit-rate :i32) (input-format :i32) (output-format :i32) (p-internal-error :addr))
  "sceM4aacEncDeleteEncoder" :ret :i32 :args ((m4aac-enc-handle :i32) (p-internal-error :addr))
  "sceM4aacEncDeleteEncoderEx" :ret :i32 :args ((context :addr) (p-internal-error :addr))
  "sceM4aacEncEncode" :ret :i32 :args ((m4aac-enc-handle :i32) (p-input :addr) (input-byte :u32) (p-output :addr) (p-output-byte :addr) (p-internal-error :addr))
  "sceM4aacEncEncodeEx" :ret :i32 :args ((context :addr) (p-input :addr) (input-byte :u32) (p-output :addr) (p-output-byte :addr) (p-internal-error :addr))
  "sceM4aacEncEncodeWithPriority" :ret :i32 :args ((m4aac-enc-handle :i32) (p-input :addr) (input-byte :u32) (p-output :addr) (p-output-byte :addr) (p-internal-error :addr) (priority :u32))
  "sceM4aacEncEncodeWithPriorityEx" :ret :i32 :args ((context :addr) (p-input :addr) (input-byte :u32) (p-output :addr) (p-output-byte :addr) (p-internal-error :addr) (priority :u32))
  "sceM4aacEncFlush" :ret :i32 :args ((m4aac-enc-handle :i32) (p-output :addr) (p-output-byte :addr) (p-internal-error :addr))
  "sceM4aacEncFlushEx" :ret :i32 :args ((context :addr) (p-output :addr) (p-output-byte :addr) (p-internal-error :addr))
  "sceM4aacEncFlushWithPriority" :ret :i32 :args ((m4aac-enc-handle :i32) (p-output :addr) (p-output-byte :addr) (p-internal-error :addr) (priority :u32))
  "sceM4aacEncFlushWithPriorityEx" :ret :i32 :args ((context :addr) (p-output :addr) (p-output-byte :addr) (p-internal-error :addr) (priority :u32))
  "sceM4aacEncGetContext" :ret :i32 :args ((context :addr))
  "sceM4aacEncInitialize" :ret :i32 :args ((context :addr))
  "sceM4aacEncTerminate" :ret :i32 :args ((context :addr)))

(defhle-todo "libSceMouse"
  "sceMouseConnectPort" :ret :i32 :args ()
  "sceMouseDebugGetDeviceId" :ret :i32 :args ((handle :i32) (device-id :addr))
  "sceMouseDeviceOpen" :ret :i32 :args ()
  "sceMouseDisconnectAll" :ret :i32 :args ()
  "sceMouseDisconnectDevice" :ret :i32 :args ()
  "sceMouseDisconnectPort" :ret :i32 :args ()
  "sceMouseExtensionGetCursor" :ret :i32 :args ((handle :i32) (cursor :addr))
  "sceMouseExtensionRead" :ret :i32 :args ((handle :i32) (data :addr) (size :u32) (num :i32))
  "sceMouseExtensionReadState" :ret :i32 :args ((handle :i32) (state :addr) (size :u32))
  "sceMouseExtensionScalePosition" :ret :i32 :args ((position :addr) (scale :u16))
  "sceMouseExtensionSetConfig" :ret :i32 :args ((handle :i32) (config :addr))
  "sceMouseExtensionSetCursor" :ret :i32 :args ((handle :i32) (cursor :i32))
  "sceMouseGetDeviceInfo" :ret :i32 :args ((device :i32) (info :addr))
  "sceMouseGetHandle" :ret :i32 :args ((user-id :i32) (type :i32) (index :i32))
  "sceMouseMbusInit" :ret :i32 :args ()
  "sceMouseReadAbsolutePosition" :ret :i32 :args ((handle :i32) (data :addr) (num :i32))
  "sceMouseResetAbsolutePosition" :ret :i32 :args ((handle :i32) (x :u16) (y :u16))
  "sceMouseSetAbsoluteHighPrecisionMode" :ret :i32 :args ((handle :i32) (mode :i32))
  "sceMouseSetAbsoluteVirtualScreenSize" :ret :i32 :args ((handle :i32) (size :i32))
  "sceMouseSetHandType" :ret :i32 :args ((handle :i32) (type :u32))
  "sceMouseSetPointerSpeed" :ret :i32 :args ((handle :i32) (speed :u32))
  "sceMouseSetProcessPrivilege" :ret :i32 :args ()
  "sceMouseVirtualDeviceAddDevice" :ret :i32 :args ()
  "sceMouseVirtualDeviceDeleteDevice" :ret :i32 :args ()
  "sceMouseVirtualDeviceGetCursor" :ret :i32 :args ())

(defhle-todo "libSceMove"
  "sceMoveClose" :ret :i32 :args ((handle :i32))
  "sceMoveGetBluetoothAddress" :ret :i32 :args ((handle :i32) (address :addr))
  "sceMoveGetCalibrationInfo" :ret :i32 :args ((handle :i32) (info :addr))
  "sceMoveGetDeviceId" :ret :i32 :args ((handle :i32) (device-id :addr))
  "sceMoveGetDeviceInfo" :ret :i32 :args ((handle :i32) (info :addr))
  "sceMoveGetExtensionPortInfo" :ret :i32 :args ((handle :i32) (data :addr))
  "sceMoveIsReproductionModel" :ret :i32 :args ((handle :i32))
  "sceMoveIsValidHandle" :ret :i32 :args ((handle :i32))
  "sceMoveOpen" :ret :i32 :args ((user-id :i32) (type :i32) (index :i32))
  "sceMoveReadStateLatest" :ret :i32 :args ((handle :i32) (data :addr))
  "sceMoveReadStateRecent" :ret :i32 :args ((handle :i32) (timestamp :i64) (data :addr) (out-count :addr))
  "sceMoveReadStateRecentForTracker" :ret :i32 :args ((handle :i32) (timestamp :i64) (data :addr) (out-count :addr))
  "sceMoveResetLightSphere" :ret :i32 :args ((handle :i32))
  "sceMoveSetCalibrationMode" :ret :i32 :args ((handle :i32) (mode :i32))
  "sceMoveSetExtensionPortOutput" :ret :i32 :args ((handle :i32) (data :addr))
  "sceMoveSetLightSphere" :ret :i32 :args ((handle :i32) (red :u8) (green :u8) (blue :u8))
  "sceMoveSetLightSphereForTracker" :ret :i32 :args ((handle :i32) (red :u8) (green :u8) (blue :u8))
  "sceMoveSetVibration" :ret :i32 :args ((handle :i32) (motor :u8))
  "sceMoveWriteCalibrationInfo" :ret :i32 :args ((handle :i32) (info :addr)))

(defhle-todo "libSceMoveTracker"
  "sceMoveTrackerCalibrateReset" :ret :i32 :args ()
  "sceMoveTrackerCalibrateYaw" :ret :i32 :args ((handle :i32) (direction :addr))
  "sceMoveTrackerCameraUpdate" :ret :i32 :args ((frames :addr))
  "sceMoveTrackerCaptureInit" :ret :i32 :args ((image-memory :addr) (capacity :i32) (interval :i32) (path :addr) (mode :i32))
  "sceMoveTrackerCaptureTerm" :ret :i32 :args ()
  "sceMoveTrackerControllersUpdate" :ret :i32 :args ((controllers :addr))
  "sceMoveTrackerGetState" :ret :i32 :args ((handle :i32) (timestamp :u64) (state :addr))
  "sceMoveTrackerGetVersion" :ret :i32 :args ()
  "sceMoveTrackerGetWorkingMemorySize" :ret :i32 :args ((total-size :addr) (processing-size :addr))
  "sceMoveTrackerInit" :ret :i32 :args ((work-memory :addr) (required-argument :u64) (pipe-id :u32) (queue-id :u32))
  "sceMoveTrackerPlayGetImages" :ret :i32 :args ((frames :addr))
  "sceMoveTrackerPlayGetStates" :ret :i32 :args ((info :addr) (states :addr))
  "sceMoveTrackerPlayStart" :ret :i32 :args ()
  "sceMoveTrackerPlayStep" :ret :i32 :args ()
  "sceMoveTrackerRecordSave" :ret :i32 :args ()
  "sceMoveTrackerRecordStart" :ret :i32 :args ()
  "sceMoveTrackerRecordStop" :ret :i32 :args ()
  "sceMoveTrackerTerm" :ret :i32 :args ())

(defhle-todo "libSceNetCtlApDialog"
  "sceNetCtlApDialogClose" :ret :i32 :args ()
  "sceNetCtlApDialogGetResult" :ret :i32 :args ((result :addr))
  "sceNetCtlApDialogGetStatus" :ret :i32 :args ()
  "sceNetCtlApDialogInitialize" :ret :i32 :args ()
  "sceNetCtlApDialogOpen" :ret :i32 :args ((param :addr))
  "sceNetCtlApDialogTerminate" :ret :i32 :args ()
  "sceNetCtlApDialogUpdateStatus" :ret :i32 :args ())

(defhle-todo "libSceNpAuth"
  "sceNpAuthGetAuthorizedAppCode" :ret :i32 :args ((request-id :i32) (parameter :addr) (code :addr) (issuer-id :addr) (authorization-required :addr)))

(defhle-todo "libSceNpAuthAuthorizedAppDialog"
  "sceNpAuthAuthorizedAppDialogClose" :ret :i32 :args ()
  "sceNpAuthAuthorizedAppDialogGetResult" :ret :i32 :args ((result :addr))
  "sceNpAuthAuthorizedAppDialogGetStatus" :ret :i32 :args ()
  "sceNpAuthAuthorizedAppDialogInitialize" :ret :i32 :args ()
  "sceNpAuthAuthorizedAppDialogOpen" :ret :i32 :args ((param :addr))
  "sceNpAuthAuthorizedAppDialogTerminate" :ret :i32 :args ()
  "sceNpAuthAuthorizedAppDialogUpdateStatus" :ret :i32 :args ())

(defhle-todo "libSceNpCommerce"
  "sceNpCommerceDialogClose" :ret :i32 :args ()
  "sceNpCommerceDialogGetStatus" :ret :i32 :args ()
  "sceNpCommerceDialogInitializeInternal" :ret :i32 :args ())

(defhle-todo "libSceNpCommon"
  "CalloutThread" "HeapAllocate" "HeapReallocate" "HeapRelease" "MemoryHeapAllocate" "MemoryHeapReallocate"
  "MemoryHeapRelease"
  "_ZN3sce2np10CancelLockC2Ev" :ret :i32 :args ()
  "_ZN3sce2np10Cancelable10LockCancelEPKciS3_" :ret :i32 :args ()
  "_ZN3sce2np10Cancelable7DestroyEv" :ret :i32 :args ()
  "_ZN3sce2np10CancelableC2Ev" :ret :i32 :args ()
  "_ZN3sce2np10CancelableD1Ev" :ret :i32 :args ()
  "_ZN3sce2np10EventQueue4ctorEv" :ret :i32 :args ()
  "_ZN3sce2np10EventQueue7EnqueueEPKvmj" :ret :i32 :args ()
  "_ZN3sce2np10EventQueueC2EP16SceNpAllocatorEx" :ret :i32 :args ()
  "_ZN3sce2np10EventQueueD0Ev" :ret :i32 :args ()
  "_ZN3sce2np10MemoryFile8TruncateEl" :ret :i32 :args ()
  "_ZN3sce2np10MemoryFileD0Ev" :ret :i32 :args ()
  "_ZN3sce2np10MemoryFileD1Ev" :ret :i32 :args ()
  "_ZN3sce2np12HttpTemplate19SetAuthInfoCallbackEPFii15SceHttpAuthTypePKcPcS5_iPPhPmPiPvESA_" :ret :i32 :args ()
  "_ZN3sce2np12HttpTemplate7DestroyEv" :ret :i32 :args ()
  "_ZN3sce2np12HttpTemplateC2Ev" :ret :i32 :args ()
  "_ZN3sce2np12HttpTemplateD1Ev" :ret :i32 :args ()
  "_ZN3sce2np12WorkerThreadD0Ev" :ret :i32 :args ()
  "_ZN3sce2np14CalloutContextD0Ev" :ret :i32 :args ()
  "_ZN3sce2np14CalloutContextD1Ev" :ret :i32 :args ()
  "_ZN3sce2np14JsonDocBuilder12BuildBufSizeEv" :ret :i32 :args ()
  "_ZN3sce2np14JsonDocBuilderC1ERKNS0_9JsonValueE" :ret :i32 :args ()
  "_ZN3sce2np14JsonDocBuilderC2ERKNS0_9JsonValueE" :ret :i32 :args ()
  "_ZN3sce2np15CancelableScope5BeginEPNS0_6HandleEPKciS5_" :ret :i32 :args ()
  "_ZN3sce2np15CancelableScopeD0Ev" :ret :i32 :args ()
  "_ZN3sce2np15CancelableScopeD1Ev" :ret :i32 :args ()
  "_ZN3sce2np16StreamReadBufferD1Ev" :ret :i32 :args ()
  "_ZN3sce2np16StreamReadBufferD2Ev" :ret :i32 :args ()
  "_ZN3sce2np18HttpConnectionPool13InvalidateAllEv" :ret :i32 :args ()
  "_ZN3sce2np20BufferedStreamReaderD1Ev" :ret :i32 :args ()
  "_ZN3sce2np3ipc10IpmiClient7ConnectEPKvm" :ret :i32 :args ()
  "_ZN3sce2np3ipc17ServiceIpmiClient10DisconnectEv" :ret :i32 :args ()
  "_ZN3sce2np3ipc17ServiceIpmiClient11TermServiceEi" :ret :i32 :args ()
  "_ZN3sce2np3ipc17ServiceIpmiClient12AbortRequestEii" :ret :i32 :args ()
  "_ZN3sce2np3ipc17ServiceIpmiClient13CreateRequestEPiiPKvm" :ret :i32 :args ()
  "_ZN3sce2np3ipc17ServiceIpmiClient15RegisterServiceEPKNS1_17ServiceClientInfoE" :ret :i32 :args ()
  "_ZN3sce2np3ipc17ServiceIpmiClient17UnregisterServiceEi" :ret :i32 :args ()
  "_ZN3sce2np3ipc17ServiceIpmiClient21CreateRequestForAsyncEPiiPKvm" :ret :i32 :args ()
  "_ZN3sce2np3ipc17ServiceIpmiClient21DeleteRequestForAsyncEii" :ret :i32 :args ()
  "_ZN3sce2np3ipc17ServiceIpmiClient7ConnectEPKvm" :ret :i32 :args ()
  "_ZN3sce2np4PathD2Ev" :ret :i32 :args ()
  "_ZN3sce2np6Handle4InitEv" :ret :i32 :args ()
  "_ZN3sce2np6HandleD1Ev" :ret :i32 :args ()
  "_ZN3sce2np6Thread4InitEPKcimm" :ret :i32 :args ()
  "_ZN3sce2np6Thread4dtorEv" :ret :i32 :args ()
  "_ZN3sce2np6ThreadD1Ev" :ret :i32 :args ()
  "_ZN3sce2np7Callout11CalloutFuncEPv" :ret :i32 :args ()
  "_ZN3sce2np7Callout4StopEv" :ret :i32 :args ()
  "_ZN3sce2np7HttpUriD1Ev" :ret :i32 :args ()
  "_ZN3sce2np8JsonBool5ClearEv" :ret :i32 :args ()
  "_ZN3sce2np8JsonFileD2Ev" :ret :i32 :args ()
  "_ZN3sce2np8JsonNull5ClearEv" :ret :void :args ((self :addr))
  "_ZN3sce2np8SelectorD2Ev" :ret :i32 :args ()
  "_ZN3sce2np8WorkItem10SetPendingEv" :ret :i32 :args ()
  "_ZN3sce2np8WorkItem10SetRunningEv" :ret :i32 :args ()
  "_ZN3sce2np8WorkItem6CancelEi" :ret :i32 :args ()
  "_ZN3sce2np8WorkItemD0Ev" :ret :i32 :args ()
  "_ZN3sce2np9HttpTrans21GetResponseStatusCodeEPNS0_6HandleEPi" :ret :i32 :args ()
  "_ZN3sce2np9HttpTrans24GetResponseContentLengthEPNS0_6HandleEPbPm" :ret :i32 :args ()
  "_ZN3sce2np9HttpTransC1EP16SceNpAllocatorEx" :ret :i32 :args ()
  "_ZN3sce2np9HttpTransD2Ev" :ret :i32 :args ()
  "_ZN3sce2np9JsonArray12AddItemArrayEPPS1_" :ret :i32 :args ()
  "_ZN3sce2np9LocalFile5CloseEv" :ret :i32 :args ()
  "_ZN3sce2np9LocalFile6RemoveEPKc" :ret :i32 :args ()
  "_ZN3sce2np9LocalFile8TruncateEl" :ret :i32 :args ()
  "_ZN3sce2np9LocalFileC1Ev" :ret :i32 :args ()
  "_ZN3sce2np9LocalFileD0Ev" :ret :i32 :args ()
  "_ZN3sce2np9WorkQueue11GetItemByIdEi" :ret :i32 :args ()
  "_ZN3sce2np9WorkQueue15GetFinishedItemENS0_14WorkItemStatusE" :ret :i32 :args ()
  "_ZN3sce2np9WorkQueue4ctorEv" :ret :i32 :args ()
  "_ZN3sce2np9WorkQueueD2Ev" :ret :i32 :args ()
  "_ZNK3sce2np10JsonNumber6GetNumEPcm" :ret :i32 :args ()
  "_ZNK3sce2np10JsonString6GetStrEPcm" :ret :i32 :args ()
  "_ZNK3sce2np10JsonString9GetLengthEv" :ret :i32 :args ()
  "_ZThn16_N3sce2np10MemoryFileD1Ev" :ret :i32 :args ()
  "_ZThn16_N3sce2np9HttpTrans5WriteEPNS0_6HandleEPKvmPm" :ret :i32 :args ()
  "_ZThn16_N3sce2np9HttpTransD0Ev" :ret :i32 :args ()
  "_ZThn8_N3sce2np10MemoryFile4ReadEPNS0_6HandleEPvmPm" :ret :i32 :args ()
  "_ZThn8_N3sce2np6HandleD1Ev" :ret :i32 :args ()
  "_ZThn8_N3sce2np9LocalFileD1Ev" :ret :i32 :args ()
  "sceNpCalloutInitCtx" :ret :i32 :args ((context :addr) (name-arg :addr) (stack-size :usize) (priority :i32) (affinity :u64))
  "sceNpCalloutStartOnCtx" :ret :i32 :args ((context :addr) (callout :addr) (usec :u32) (handler :addr) (arg :addr))
  "sceNpCalloutStartOnCtx64" :ret :i32 :args ((context :addr) (callout :addr) (usec :u64) (handler :addr) (arg :addr))
  "sceNpCalloutStopOnCtx" :ret :i32 :args ((context :addr) (callout :addr) (was-pending :addr))
  "sceNpCalloutTermCtx" :ret :void :args ((context :addr))
  "sceNpCloseSema" :ret :i32 :args ()
  "sceNpJsonParse" :ret :i32 :args ((guest-context :addr) (data :addr) (length :i32))
  "sceNpJsonParseBuf" :ret :i32 :args ((guest-context :addr) (data :addr) (length :i32))
  "sceNpJsonParseBufInit" :ret :i32 :args ((guest-context :addr) (rules :addr) (key :addr) (key-size :usize) (value :addr) (value-size :usize) (callback :addr) (user :addr))
  "sceNpJsonParseEx" :ret :i32 :args ((guest-context :addr) (data :addr) (length :i32))
  "sceNpJsonParseExInit" :ret :i32 :args ((guest-context :addr) (rules :addr) (key :addr) (key-size :usize) (value :addr) (value-size :usize) (callback :addr) (user :addr))
  "sceNpJsonParseInit" :ret :i32 :args ((guest-context :addr) (rules :addr) (callback :addr) (user :addr))
  "sceNpOpenSema" :ret :i32 :args ()
  "sceNpServerErrorJsonGetErrorCode" :ret :i32 :args ((http-status :i32) (json :addr) (length :usize))
  "sceNpServerErrorJsonMultiGetErrorCode" :ret :i32 :args ((http-status :i32) (json :addr) (length :usize))
  "sceNpServerErrorJsonParse" :ret :i32 :args ((guest-context :addr) (data :addr) (length :i32))
  "sceNpServerErrorJsonParseInit" :ret :i32 :args ((guest-context :addr) (result :addr))
  "sceNpServerErrorJsonParseMultiInit" :ret :i32 :args ((guest-context :addr) (result :addr))
  "sceNpUtilGetDbgCommerce" :ret :i32 :args ()
  "sceNpUtilGetEnv" :ret :i32 :args ()
  "sceNpUtilGetSystemLanguage" :ret :i32 :args ()
  "sceNpUtilGetWebApi2FakeRateLimitTarget" :ret :i32 :args ()
  "sceNpXmlParse" :ret :i32 :args ())

(defhle-todo "libSceNpEntitlementAccess"
  "sceNpEntitlementAccessGetAddcontEntitlementInfoIndividual" :ret :i32 :args ((user-id :i32) (service-label :u32) (entitlement-label :addr) (info :addr))
  "sceNpEntitlementAccessGetAddcontEntitlementInfoListIndividual" :ret :i32 :args ((user-id :i32) (service-label :u32) (list :addr) (list-num :u32) (hit-num :addr))
  "sceNpEntitlementAccessPollConsumableEntitlementInfo" :ret :i32 :args ((request-id :i64) (result :addr) (info :addr))
  "sceNpEntitlementAccessRequestConsumableEntitlementInfo" :ret :i32 :args ((user-id :i32) (service-label :u32) (entitlement-label :addr) (request-id :addr))
  "sceNpEntitlementAccessRequestConsumeEntitlement" :ret :i32 :args ((user-id :i32) (service-label :u32) (entitlement-label :addr) (transaction-id :addr) (use-count :i32) (request-id :addr)))

(defhle-todo "libSceNpEulaDialog"
  "sceNpEulaDialogCheckVersion" :ret :i32 :args ((user-id :i32) (value :i32) (callback :addr) (userdata :addr))
  "sceNpEulaDialogCheckVersionAbort" :ret :i32 :args ()
  "sceNpEulaDialogClose" :ret :i32 :args ()
  "sceNpEulaDialogGetResult" :ret :i32 :args ((result :addr))
  "sceNpEulaDialogGetStatus" :ret :i32 :args ()
  "sceNpEulaDialogInitialize" :ret :i32 :args ()
  "sceNpEulaDialogOpen" :ret :i32 :args ((param :addr))
  "sceNpEulaDialogTerminate" :ret :i32 :args ()
  "sceNpEulaDialogUpdateStatus" :ret :i32 :args ())

(defhle-todo "libSceNpFriendListDialog"
  "sceNpFriendListDialogClose" :ret :i32 :args ()
  "sceNpFriendListDialogGetResult" :ret :i32 :args ((result :addr))
  "sceNpFriendListDialogGetResultA" :ret :i32 :args ((result :addr))
  "sceNpFriendListDialogGetStatus" :ret :i32 :args ()
  "sceNpFriendListDialogInitialize" :ret :i32 :args ()
  "sceNpFriendListDialogOpen" :ret :i32 :args ((param :addr))
  "sceNpFriendListDialogOpenA" :ret :i32 :args ((param :addr))
  "sceNpFriendListDialogTerminate" :ret :i32 :args ()
  "sceNpFriendListDialogUpdateStatus" :ret :i32 :args ())

(defhle-todo "libSceNpGameIntent"
  "sceNpAppLauncherInitialize" :ret :i32 :args ((init-param :addr))
  "sceNpAppLauncherLaunchApp" :ret :i32 :args ((arg0 :i32) (arg2 :addr) (arg3 :addr))
  "sceNpAppLauncherTerminate" :ret :i32 :args ()
  "sceNpGameIntentGetPermittedIntentTypes" :ret :i32 :args ()
  "sceNpGameIntentGetUdsNpComId" :ret :i32 :args ()
  "sceNpGameIntentInfoInit" :ret :i32 :args ((info :addr))
  "sceNpGameIntentInitParamInit" :ret :i32 :args ((param :addr))
  "sceNpGameIntentLaunchApp" :ret :i32 :args ()
  "sceNpGameIntentLaunchApp2" :ret :i32 :args ()
  "sceNpGameIntentLaunchAppForPinvoke" :ret :i32 :args ()
  "sceNpGameIntentLaunchAppRequestToGkp" :ret :i32 :args ()
  "sceNpGameIntentNotifyAppLaunched" :ret :i32 :args ()
  "sceNpGameIntentRemoveLaunchCallback" :ret :i32 :args ()
  "sceNpGameIntentRequest" :ret :i32 :args ()
  "sceNpGameIntentVshInitialize" :ret :i32 :args ()
  "sceNpGameIntentVshTerminate" :ret :i32 :args ()
  "sceNpSessionServiceGetJoinedPartySession" :ret :i32 :args ()
  "sceNpSessionServiceGetRunningGamePlayerSession" :ret :i32 :args ()
  "sceNpSessionServiceInitialize" :ret :i32 :args ()
  "sceNpSessionServiceSendPlayerSessionInvitations" :ret :i32 :args ()
  "sceNpSessionServiceSendPlayerSessionRequestToJoin" :ret :i32 :args ()
  "sceNpSessionServiceTerminate" :ret :i32 :args ())

(defhle-todo "libSceNpManager"
  "#+fUJ4QmdNxg" :ret :i32 :args ()
  "#-1Q057TFjDE" :ret :i32 :args ()
  "#-5ZuQ1HlZNY" :ret :i32 :args ()
  "#-OrDVMqLIG4" :ret :u64 :args ((object :addr))
  "#-QFXnlDhLNM" :ret :i32 :args ()
  "#095ladq7hQ8" :ret :i32 :args ()
  "#0cZdUbbTaMw" :ret :i32 :args ()
  "#1I4EiKvohEo" :ret :i32 :args ()
  "#2o4V3QCvnfg" :ret :i32 :args ()
  "#397uJvLrlrM" :ret :i32 :args ()
  "#3sU9cWXBN98" :ret :void :args ()
  "#4gVqbwFkKGY" :ret :i32 :args ()
  "#5FWkeFFM1WI" :ret :i32 :args ()
  "#5PZ+-JHIT4c" :ret :i32 :args ()
  "#5vBBomYPg+s" :ret :i32 :args ()
  "#6Xm6QTvYTTg" :ret :i32 :args ()
  "#70N4VzVCpQg" :ret :i32 :args ()
  "#7d3y0wXbeGY" :ret :void :args ()
  "#81ldjv-ybsA" :ret :i32 :args ()
  "#899ScRQvFV0" :ret :i32 :args ()
  "#8weiQyIdI3A" :ret :i32 :args ((user-id :i32) (buffer :addr))
  "#AydqLDpvliU" :ret :i32 :args ()
  "#BQA2KNZr2H0" :ret :bool :args ((left :addr) (right :addr))
  "#DDiKTyHJivk" :ret :i32 :args ()
  "#DOzHoIo+UK8" :ret :i32 :args ()
  "#Dw8yC2rYpT0" :ret :i32 :args ()
  "#ETxHcJD5oXQ" :ret :i32 :args ()
  "#EtNn1ccn8Ag" :ret :i32 :args ()
  "#FN+wQFzswlE" :ret :i32 :args ()
  "#FkASC9R1kx4" :ret :i32 :args ()
  "#G6+sdb0fbv8" :ret :i32 :args ()
  "#GRp4UNp-eCM" :ret :i32 :args ()
  "#Gv4cB8leZaU" :ret :bool :args ((object :addr) (value :i32))
  "#IIlDaVo7WP4" :ret :i32 :args ()
  "#IfxfTgE2NAc" :ret :i32 :args ()
  "#JYo9EMmaQ7s" :ret :i32 :args ()
  "#Jj4yV5S0Eqw" :ret :i32 :args ()
  "#JkRtteRXHYw" :ret :i32 :args ()
  "#K3B--gWssAk" :ret :i32 :args ()
  "#L1nYyNP96jo" :ret :i32 :args ()
  "#LOWrIw66+LQ" :ret :i32 :args ()
  "#OCHXnB7YbzM" :ret :i32 :args ()
  "#P0MZl8cQW78" :ret :i32 :args ()
  "#Q49ghYqIP88" :ret :i32 :args ()
  "#QZJ5fC0tP8M" :ret :i32 :args ()
  "#Qcfj2Iu7f3U" :ret :i32 :args ()
  "#TEoGLlZg+r0" :ret :i32 :args ()
  "#TICPek76Nqc" :ret :i32 :args ()
  "#ThztfmL2j0Y" :ret :i32 :args ()
  "#VCYDmZygruk" :ret :i32 :args ()
  "#VisjSq4l+Aw" :ret :i32 :args ()
  "#WNGXUCbdhko" :ret :i32 :args ()
  "#WmA5X4w-4Sg" :ret :i32 :args ()
  "#WxLcN76q19o" :ret :i32 :args ()
  "#Wzgnd+m18pQ" :ret :i32 :args ()
  "#XbMB+c1klnE" :ret :i32 :args ()
  "#XcJr6IO6YVU" :ret :i32 :args ()
  "#ZEHVWGnY1vI" :ret :i32 :args ()
  "#aQaOGIVChN4" :ret :i32 :args ()
  "#aqQDBO03Uw4" :ret :i32 :args ()
  "#b1nDsAsD4Fo" :ret :bool :args ((left :addr) (right :addr))
  "#ckzOf3ihNWs" :ret :i32 :args ()
  "#dQ8bBTwkMwg" :ret :i32 :args ()
  "#dg8Hm7kd4lg" :ret :i32 :args ()
  "#e-J4TWuAGlw" :ret :i32 :args ()
  "#enOG3JM+sFE" :ret :i32 :args ()
  "#gQygKbb3w6E" :ret :i32 :args ()
  "#gg2CzDord9E" :ret :i32 :args ()
  "#hABPod2fe5Y" :ret :i32 :args ()
  "#hNBwchvmG90" :ret :i32 :args ()
  "#hT6stxLyZpg" :ret :i32 :args ()
  "#hmUTinCeFlQ" :ret :i32 :args ()
  "#i8Iq1bRTvBI" :ret :i32 :args ()
  "#i9PldiC93Dg" :ret :i32 :args ()
  "#iC9I+uYJfAw" :ret :i32 :args ()
  "#j26eOWbUwwo" :ret :i32 :args ()
  "#j6YmS-P2zAA" :ret :bool :args ((left :addr) (right :addr))
  "#jwp0ATrWM+w" :ret :i32 :args ()
  "#kpLofCwJceQ" :ret :i32 :args ()
  "#krFzyfMTVKo" :ret :i32 :args ()
  "#ksopIxjKA6g" :ret :i32 :args ()
  "#lB7tiCkrHcw" :ret :i32 :args ()
  "#lQfpsyGl4Nc" :ret :i32 :args ()
  "#lTaV2Wd+8YA" :ret :i32 :args ()
  "#lekBhfAviCg" :ret :i32 :args ()
  "#mMqV4jGYBzE" :ret :i32 :args ()
  "#nCZMI3Hdzb4" :ret :i32 :args ()
  "#p7wseS6VIsU" :ret :i32 :args ()
  "#q7oPgJVIywI" :ret :i32 :args ()
  "#s7LodS0Puh8" :ret :i32 :args ()
  "#sUonpM7eAg8" :ret :i32 :args ()
  "#syPuHCOrl-M" :ret :i32 :args ()
  "#tCmBna70C6w" :ret :i32 :args ()
  "#tHq7rNTBQp0" :ret :i32 :args ()
  "#tmnDjDmI3AI" :ret :i32 :args ()
  "#u4zM1slIDrI" :ret :i32 :args ()
  "#ue6sId17JRE" :ret :i32 :args ()
  "#ukG+D0QVfuQ" :ret :i32 :args ()
  "#uqHeyEjZlpA" :ret :i32 :args ()
  "#v+6TY5GrDHA" :ret :i32 :args ()
  "#vWxlv7-lH78" :ret :void :args ()
  "#vsJdqui4uB8" :ret :i32 :args ()
  "#wN0tvi6mb3o" :ret :i32 :args ()
  "#wfhYv1uGwqE" :ret :i32 :args ()
  "#wfjSUV5QuDQ" :ret :i32 :args ()
  "#wzijRFAxDnk" :ret :i32 :args ()
  "#y2cDXtZoz2s" :ret :i32 :args ()
  "#z8eiw8+UfEo" :ret :void :args ()
  "_ZN3sce2np11NpHttpTransC1EP16SceNpAllocatorEx" :ret :i32 :args ()
  "_ZN3sce2np11NpHttpTransC2EP16SceNpAllocatorEx" :ret :i32 :args ()
  "_ZN3sce2np11NpHttpTransD0Ev" :ret :i32 :args ()
  "_ZN3sce2np11NpHttpTransD1Ev" :ret :i32 :args ()
  "_ZN3sce2np11NpHttpTransD2Ev" :ret :i32 :args ()
  "_ZN3sce2np12NpHttpClient23CloseAllIdleConnectionsEv" :ret :i32 :args ()
  "_ZN3sce2np12NpHttpClient4InitEii" :ret :i32 :args ()
  "_ZN3sce2np12NpHttpClientC1EP16SceNpAllocatorEx" :ret :i32 :args ()
  "_ZN3sce2np12NpHttpClientC2EP16SceNpAllocatorEx" :ret :i32 :args ()
  "_ZN3sce2np12NpHttpClientD0Ev" :ret :i32 :args ()
  "_ZN3sce2np12NpHttpClientD1Ev" :ret :i32 :args ()
  "_ZN3sce2np12NpHttpClientD2Ev" :ret :i32 :args ()
  "_ZN3sce2np3ipc14service_client10EndRequestEii" :ret :i32 :args ()
  "_ZN3sce2np3ipc14service_client11InitServiceEi" :ret :i32 :args ()
  "_ZN3sce2np3ipc14service_client11TermServiceEi" :ret :i32 :args ()
  "_ZN3sce2np3ipc14service_client11WaitRequestEiij" :ret :i32 :args ()
  "_ZN3sce2np3ipc14service_client12AbortRequestEii" :ret :i32 :args ()
  "_ZN3sce2np3ipc14service_client12BeginRequestEii" :ret :i32 :args ()
  "_ZN3sce2np3ipc14service_client13CreateRequestEimPKvPi" :ret :i32 :args ()
  "_ZN3sce2np3ipc14service_client13DeleteRequestEii" :ret :i32 :args ()
  "_ZN3sce2np3ipc14service_client13GetIpmiClientEv" :ret :i32 :args ()
  "_ZN3sce2np3ipc14service_client13PollEventFlagEijmjPm" :ret :i32 :args ()
  "_ZN3sce2np3ipc14service_client13WaitEventFlagEijmjPmj" :ret :i32 :args ()
  "_ZN3sce2np3ipc14service_client14PollEventQueueEiPvm" :ret :i32 :args ()
  "_ZN3sce2np8NpTicketC1EP16SceNpAllocatorEx" :ret :i32 :args ()
  "_ZN3sce2np8NpTicketC2EP16SceNpAllocatorEx" :ret :i32 :args ()
  "_ZThn16_N3sce2np11NpHttpTransD0Ev" :ret :i32 :args ()
  "_ZThn16_N3sce2np11NpHttpTransD1Ev" :ret :i32 :args ()
  "_ZThn8_N3sce2np11NpHttpTransD0Ev" :ret :i32 :args ()
  "_ZThn8_N3sce2np11NpHttpTransD1Ev" :ret :i32 :args ()
  "_sceNpIpcCreateMemoryFromKernel" :ret :i32 :args ((size :u64) (name-arg :addr))
  "_sceNpIpcCreateMemoryFromPool" :ret :i32 :args ((size :u64) (base :addr) (name-arg :addr))
  "_sceNpIpcDestroyMemory" :ret :i32 :args ()
  "_sceNpIpcFreeImpl" :ret :void :args ((pointer :addr) (context :addr))
  "_sceNpIpcGetNpMemAllocator" :ret :addr :args ()
  "_sceNpIpcMallocImpl" :ret :addr :args ((size :usize) (context :addr))
  "_sceNpIpcReallocImpl" :ret :addr :args ((pointer :addr) (size :usize) (context :addr))
  "_sceNpManagerCreateMemoryFromKernel" :ret :i32 :args ((size :u64) (name-arg :addr))
  "_sceNpManagerCreateMemoryFromPool" :ret :i32 :args ((size :u64) (base :addr) (name-arg :addr))
  "_sceNpManagerDestroyMemory" :ret :i32 :args ()
  "_sceNpManagerFreeImpl" :ret :void :args ((pointer :addr) (context :addr))
  "_sceNpManagerGetNpMemAllocator" :ret :addr :args ()
  "_sceNpManagerMallocImpl" :ret :addr :args ((size :usize) (context :addr))
  "_sceNpManagerReallocImpl" :ret :addr :args ((pointer :addr) (size :usize) (context :addr))
  "sceNpAsmClientAbortRequest" :ret :i32 :args ()
  "sceNpAsmClientClearNpTitleToken" :ret :i32 :args ()
  "sceNpAsmClientClearNpTitleTokenA" :ret :i32 :args ()
  "sceNpAsmClientCreateRequest2" :ret :i32 :args ()
  "sceNpAsmClientCreateResourceContext" :ret :i32 :args ()
  "sceNpAsmClientCreateResourceContext2" :ret :i32 :args ()
  "sceNpAsmClientDeleteRequest" :ret :i32 :args ()
  "sceNpAsmClientDeleteResourceContext" :ret :i32 :args ()
  "sceNpAsmClientDeleteResourceContext2" :ret :i32 :args ()
  "sceNpAsmClientExtInitialize" :ret :i32 :args ()
  "sceNpAsmClientGetAppId" :ret :i32 :args ()
  "sceNpAsmClientGetCacheControlMaxAge" :ret :i32 :args ()
  "sceNpAsmClientGetGameNpTitleInfo" :ret :i32 :args ()
  "sceNpAsmClientGetGameNpTitleToken" :ret :i32 :args ()
  "sceNpAsmClientGetGameTitleBanInfo" :ret :i32 :args ()
  "sceNpAsmClientGetNpComInfo2" :ret :i32 :args ()
  "sceNpAsmClientGetNpComInfo2A" :ret :i32 :args ()
  "sceNpAsmClientGetNpComInfo2WithHmac" :ret :i32 :args ()
  "sceNpAsmClientGetNpComInfo3" :ret :i32 :args ()
  "sceNpAsmClientGetNpComInfo4" :ret :i32 :args ()
  "sceNpAsmClientGetNpTitleId" :ret :i32 :args ()
  "sceNpAsmClientGetNpTitleToken" :ret :i32 :args ()
  "sceNpAsmClientGetNpTitleToken2" :ret :i32 :args ()
  "sceNpAsmClientGetNpTitleTokenA" :ret :i32 :args ()
  "sceNpAsmClientGetRelatedGameNpTitleIds" :ret :i32 :args ()
  "sceNpAsmClientGetRelatedGameNpTitleIdsA" :ret :i32 :args ()
  "sceNpAsmClientGetRelatedGameNpTitleIdsResult" :ret :i32 :args ()
  "sceNpAsmClientGetServiceBaseUrl" :ret :i32 :args ()
  "sceNpAsmClientGetServiceBaseUrlA" :ret :i32 :args ()
  "sceNpAsmClientGetServiceBaseUrlWithNpTitleId" :ret :i32 :args ()
  "sceNpAsmClientGetServiceBaseUrlWithNpTitleIdA" :ret :i32 :args ()
  "sceNpAsmClientGetServiceIdInfo" :ret :i32 :args ()
  "sceNpAsmClientGetServiceIdInfoA" :ret :i32 :args ()
  "sceNpAsmGenerateNpTitleToken" :ret :i32 :args ()
  "sceNpAsmGenerateNpTitleToken2" :ret :i32 :args ()
  "sceNpAsmGetNpCommInfo" :ret :i32 :args ()
  "sceNpAsmGetNpCommInfo2" :ret :i32 :args ()
  "sceNpAsmGetRelatedGameNpTitleIds" :ret :i32 :args ()
  "sceNpAsmGetServiceBaseUrl" :ret :i32 :args ()
  "sceNpAsmGetServiceIdInfo" :ret :i32 :args ()
  "sceNpIntGetAppType" :ret :i32 :args ()
  "sceNpIntGetGamePresenceStatus" :ret :i32 :args ()
  "sceNpIntGetNpTitleId" :ret :i32 :args ()
  "sceNpIntGetNpTitleIdSecret" :ret :i32 :args ()
  "sceNpIntRegisterCheckCallback" :ret :i32 :args ()
  "sceNpIntRegisterGamePresenceCallback" :ret :i32 :args ()
  "sceNpIntUnregisterCheckCallback" :ret :i32 :args ()
  "sceNpManagerIntAddActiveSigninStateCallback" :ret :i32 :args ()
  "sceNpManagerIntAddOnlineIdChangeCallback" :ret :i32 :args ()
  "sceNpManagerIntAddPlusMemberTypeCallback" :ret :i32 :args ()
  "sceNpManagerIntAddSigninStateCallback" :ret :i32 :args ()
  "sceNpManagerIntBindSandbox" :ret :i32 :args ()
  "sceNpManagerIntCheckNpAvailability" :ret :i32 :args ()
  "sceNpManagerIntCheckNpAvailabilityByPid" :ret :i32 :args ()
  "sceNpManagerIntCheckNpState" :ret :i32 :args ()
  "sceNpManagerIntCheckNpStateA" :ret :i32 :args ()
  "sceNpManagerIntClearAdultToChildConversionFlag" :ret :i32 :args ()
  "sceNpManagerIntClearBcAccessToken" :ret :i32 :args ()
  "sceNpManagerIntClearGameAccessToken" :ret :i32 :args ()
  "sceNpManagerIntClearOnlineIdChangeFlag" :ret :i32 :args ()
  "sceNpManagerIntClearTicket" :ret :i32 :args ()
  "sceNpManagerIntClearUsedFlag" :ret :i32 :args ()
  "sceNpManagerIntClearVshAccessToken" :ret :i32 :args ()
  "sceNpManagerIntCreateAuthenticationTicket" :ret :i32 :args ()
  "sceNpManagerIntCreateLocalSandboxAdminLoginContext" :ret :i32 :args ()
  "sceNpManagerIntCreateLoginContext" :ret :i32 :args ()
  "sceNpManagerIntCreateLoginRequest" :ret :i32 :args ()
  "sceNpManagerIntDeleteLoginContext" :ret :i32 :args ()
  "sceNpManagerIntGetAccessTokenViaImplicitFlow" :ret :i32 :args ()
  "sceNpManagerIntGetAccountCountry" :ret :i32 :args ()
  "sceNpManagerIntGetAdultToChildConversionFlag" :ret :i32 :args ()
  "sceNpManagerIntGetBcAccessToken" :ret :i32 :args ()
  "sceNpManagerIntGetBcAccessTokenWithCheck" :ret :i32 :args ()
  "sceNpManagerIntGetCachedAccountInfo" :ret :i32 :args ()
  "sceNpManagerIntGetClientCredentialAccessToken" :ret :i32 :args ()
  "sceNpManagerIntGetClientCredentialJwtAccessToken" :ret :i32 :args ()
  "sceNpManagerIntGetGameAccessToken" :ret :i32 :args ()
  "sceNpManagerIntGetIssuerId" :ret :i32 :args ()
  "sceNpManagerIntGetLocalSandboxAdminSigninState" :ret :i32 :args ()
  "sceNpManagerIntGetParentalControlInfo" :ret :i32 :args ()
  "sceNpManagerIntGetPlusMemberType" :ret :i32 :args ()
  "sceNpManagerIntGetSandboxList" :ret :i32 :args ()
  "sceNpManagerIntGetSandboxState" :ret :i32 :args ()
  "sceNpManagerIntGetSigninTelemetryInfo" :ret :i32 :args ()
  "sceNpManagerIntGetStreamingSandboxSecret" :ret :i32 :args ()
  "sceNpManagerIntGetTicket" :ret :i32 :args ()
  "sceNpManagerIntGetTicketA" :ret :i32 :args ()
  "sceNpManagerIntGetTitleToken" :ret :i32 :args ()
  "sceNpManagerIntGetTitleTokenWithCheck" :ret :i32 :args ()
  "sceNpManagerIntGetUserList" :ret :i32 :args ()
  "sceNpManagerIntGetVshAccessToken" :ret :i32 :args ()
  "sceNpManagerIntGetVshAccessTokenWithCheck" :ret :i32 :args ()
  "sceNpManagerIntGetVshSandboxClientId" :ret :i32 :args ()
  "sceNpManagerIntLoginAuthenticate" :ret :i32 :args ()
  "sceNpManagerIntLoginBind" :ret :i32 :args ()
  "sceNpManagerIntLoginCreateAuthenticationTicket" :ret :i32 :args ()
  "sceNpManagerIntLoginGetAccessToken" :ret :i32 :args ()
  "sceNpManagerIntLoginGetAccessTokenViaImplicitFlow" :ret :i32 :args ()
  "sceNpManagerIntLoginGetAccountId" :ret :i32 :args ()
  "sceNpManagerIntLoginGetAuthenticateResponse" :ret :i32 :args ()
  "sceNpManagerIntLoginGetDeviceCodeInfo" :ret :i32 :args ()
  "sceNpManagerIntLoginGetOnlineId" :ret :i32 :args ()
  "sceNpManagerIntLoginGetUserId" :ret :i32 :args ()
  "sceNpManagerIntLoginResetSsoToken" :ret :i32 :args ()
  "sceNpManagerIntLoginRevalidatePassword" :ret :i32 :args ()
  "sceNpManagerIntLoginSetUserId" :ret :i32 :args ()
  "sceNpManagerIntLoginSignin" :ret :i32 :args ()
  "sceNpManagerIntLoginValidateKratosAuthCode" :ret :i32 :args ()
  "sceNpManagerIntLoginVerifyDeviceCode" :ret :i32 :args ()
  "sceNpManagerIntPfAuth" :ret :i32 :args ()
  "sceNpManagerIntRemoveActiveSigninStateCallback" :ret :i32 :args ()
  "sceNpManagerIntRemoveOnlineIdChangeCallback" :ret :i32 :args ()
  "sceNpManagerIntRemovePlusMemberTypeCallback" :ret :i32 :args ()
  "sceNpManagerIntRemoveSigninStateCallback" :ret :i32 :args ()
  "sceNpManagerIntRevalidatePassword" :ret :i32 :args ()
  "sceNpManagerIntSetPlusMemberTypeNB" :ret :i32 :args ()
  "sceNpManagerIntSetRequestHeader" :ret :i32 :args ()
  "sceNpManagerIntSetStreamingSandboxSecret" :ret :i32 :args ()
  "sceNpManagerIntSetTimeout" :ret :i32 :args ()
  "sceNpManagerIntSignout" :ret :i32 :args ()
  "sceNpManagerIntSignoutLocalSandboxAdmin" :ret :i32 :args ()
  "sceNpManagerIntSubmitUserCode" :ret :i32 :args ()
  "sceNpManagerIntTemporarySignout" :ret :i32 :args ()
  "sceNpManagerIntUpdateBcAccessToken" :ret :i32 :args ()
  "sceNpManagerIntUpdateVshAccessToken" :ret :i32 :args ()
  "sceNpManagerPrxStartVsh" :ret :i32 :args ()
  "sceNpManagerPrxStopVsh" :ret :i32 :args ()
  "sceNpManagerSdkUtilConvertOldAuthServerError" :ret :i32 :args ()
  "sceNpNotifyPlusFeature" :ret :i32 :args ((param :addr))
  "sceNpPush2CreateUserContext" :ret :i32 :args ()
  "sceNpPush2DeleteUserContext" :ret :i32 :args ()
  "sceNpPush2RegisterDataType" :ret :i32 :args ()
  "sceNpPush2RegisterExtendedDataFilter" :ret :i32 :args ()
  "sceNpPush2RegisterNotificationExCallback" :ret :i32 :args ()
  "sceNpPush2SendPushStatisticsDataSystemTelemetry" :ret :i32 :args ()
  "sceNpPush2SetDataType" :ret :i32 :args ()
  "sceNpPush2SetNpCommunicationId" :ret :i32 :args ()
  "sceNpPush2SetPushContextId" :ret :i32 :args ()
  "sceNpPush2UnregisterDataType" :ret :i32 :args ()
  "sceNpPush2UnregisterExtendedDataFilter" :ret :i32 :args ()
  "sceNpPush2UnregisterNotificationExCallback" :ret :i32 :args ()
  "sceNpPush2UnsetDataType" :ret :i32 :args ()
  "sceNpPush2UnsetNpCommunicationId" :ret :i32 :args ()
  "sceNpPush2UnsetPushContextId" :ret :i32 :args ()
  "sceNpPush2WaitCallback" :ret :i32 :args ()
  "sceNpPushIntBeginInactive" :ret :i32 :args ()
  "sceNpPushIntEndInactive" :ret :i32 :args ()
  "sceNpPushIntGetBindUserState" :ret :i32 :args ()
  "sceNpPushIntRegisterNotificationPacketCallback" :ret :i32 :args ()
  "sceNpPushIntUnregisterNotificationPacketCallback" :ret :i32 :args ()
  "sceNpPushRegisterExtendedDataFilter" :ret :i32 :args ()
  "sceNpPushRegisterNotificationExCallback" :ret :i32 :args ()
  "sceNpPushSetNpCommunicationId" :ret :i32 :args ()
  "sceNpPushStartNotification" :ret :i32 :args ()
  "sceNpPushStartNotificationA" :ret :i32 :args ()
  "sceNpPushStopNotification" :ret :i32 :args ()
  "sceNpPushStopNotificationA" :ret :i32 :args ()
  "sceNpPushUnregisterExtendedDataFilter" :ret :i32 :args ()
  "sceNpPushUnregisterNotificationCallback" :ret :i32 :args ()
  "sceNpPushUnsetNpCommunicationId" :ret :i32 :args ()
  "sceNpSandboxIntAbortRequest" :ret :i32 :args ()
  "sceNpSandboxIntCreateRequest" :ret :i32 :args ()
  "sceNpSandboxIntDeleteRequest" :ret :i32 :args ()
  "sceNpSandboxIntGetStreamingSandboxSecret" :ret :i32 :args ()
  "sceNpSandboxIntSetStreamingSandboxSecret" :ret :i32 :args ()
  "sceNpServiceClientInit" :ret :i32 :args ()
  "sceNpServiceClientTerm" :ret :i32 :args ()
  "sceNpSetAdditionalScope" :ret :i32 :args ()
  "sceNpSetNpTitleIdVsh" :ret :i32 :args ()
  "sceNpSnsFacebookCreateRequest" :ret :i32 :args ()
  "sceNpSnsFacebookDeleteRequest" :ret :i32 :args ()
  "sceNpSnsFacebookGetAccessToken" :ret :i32 :args ()
  "sceNpTpipAbortRequest" :ret :i32 :args ()
  "sceNpTpipCheckPlus" :ret :i32 :args ()
  "sceNpTpipCheckPremium" :ret :i32 :args ()
  "sceNpTpipCreateRequest" :ret :i32 :args ()
  "sceNpTpipDeleteRequest" :ret :i32 :args ()
  "sceNpTpipSetCommerceDialogPremiumResult" :ret :i32 :args ()
  "sceNpTpipSetPrimaryDeviceAccountIdList" :ret :i32 :args ()
  "sceNpUnknown_8weiQyIdI3A" "sceNpUnknown_WxLcN76q19o")

(defhle-todo "libSceNpMatching2"
  "sceNpMatching2AbortContextStart" :ret :i32 :args ((ctx-id :u16))
  "sceNpMatching2ContextStart" :ret :i32 :args ((ctx-id :u16) (timeout :u64))
  "sceNpMatching2ContextStop" :ret :i32 :args ((ctx-id :u16))
  "sceNpMatching2CreateContext" :ret :i32 :args ((param :addr) (ctx-id :addr))
  "sceNpMatching2CreateContextA" :ret :i32 :args ((param :addr) (ctx-id :addr))
  "sceNpMatching2CreateContextInternal" :ret :i32 :args ()
  "sceNpMatching2CreateJoinRoom" :ret :i32 :args ()
  "sceNpMatching2CreateJoinRoomA" :ret :i32 :args ()
  "sceNpMatching2DestroyContext" :ret :i32 :args ((ctx-id :u16))
  "sceNpMatching2GetLobbyInfoList" :ret :i32 :args ()
  "sceNpMatching2GetLobbyMemberDataInternal" :ret :i32 :args ()
  "sceNpMatching2GetLobbyMemberDataInternalList" :ret :i32 :args ()
  "sceNpMatching2GetMemoryInfo" :ret :i32 :args ()
  "sceNpMatching2GetRoomDataExternalList" :ret :i32 :args ()
  "sceNpMatching2GetRoomDataInternal" :ret :i32 :args ((ctx-id :u16) (request :addr) (request-opt :addr) (request-id :addr))
  "sceNpMatching2GetRoomJoinedSlotMaskLocal" :ret :i32 :args ((ctx-id :u16) (room-id :u64) (joined-slot-mask :addr))
  "sceNpMatching2GetRoomMemberDataExternalList" :ret :i32 :args ()
  "sceNpMatching2GetRoomMemberDataInternal" :ret :i32 :args ()
  "sceNpMatching2GetRoomMemberIdListLocal" :ret :i32 :args ()
  "sceNpMatching2GetRoomPasswordLocal" :ret :i32 :args ()
  "sceNpMatching2GetServerId" :ret :i32 :args ((ctx-id :u16) (server-id :addr))
  "sceNpMatching2GetSignalingOptParamLocal" :ret :i32 :args ()
  "sceNpMatching2GetSslMemoryInfo" :ret :i32 :args ()
  "sceNpMatching2GetUserInfoList" :ret :i32 :args ((ctx-id :u16) (request :addr) (request-opt :addr) (request-id :addr))
  "sceNpMatching2GetUserInfoListA" :ret :i32 :args ()
  "sceNpMatching2GetWorldIdArrayForAllServers" :ret :i32 :args ((ctx-id :u16) (world-ids :addr) (world-ids-num :u64) (result-num :addr))
  "sceNpMatching2GetWorldInfoList" :ret :i32 :args ((ctx-id :u16) (request :addr) (request-opt :addr) (request-id :addr))
  "sceNpMatching2GrantRoomOwner" :ret :i32 :args ()
  "sceNpMatching2Initialize" :ret :i32 :args ((param :addr))
  "sceNpMatching2JoinLobby" :ret :i32 :args ()
  "sceNpMatching2JoinRoom" :ret :i32 :args ()
  "sceNpMatching2JoinRoomA" :ret :i32 :args ((ctx-id :u16) (request :addr) (request-opt :addr) (request-id :addr))
  "sceNpMatching2KickoutRoomMember" :ret :i32 :args ()
  "sceNpMatching2LeaveLobby" :ret :i32 :args ()
  "sceNpMatching2LeaveRoom" :ret :i32 :args ((ctx-id :u16) (request :addr) (request-opt :addr) (request-id :addr))
  "sceNpMatching2RegisterContextCallback" :ret :i32 :args ((callback :addr) (userdata :addr))
  "sceNpMatching2RegisterLobbyEventCallback" :ret :i32 :args ((ctx-id :u16) (callback :addr) (userdata :addr))
  "sceNpMatching2RegisterLobbyMessageCallback" :ret :i32 :args ((ctx-id :u16) (callback :addr) (userdata :addr))
  "sceNpMatching2RegisterManualUdpSignalingCallback" :ret :i32 :args ()
  "sceNpMatching2RegisterRoomEventCallback" :ret :i32 :args ((ctx-id :u16) (callback :addr) (userdata :addr))
  "sceNpMatching2RegisterRoomMessageCallback" :ret :i32 :args ((ctx-id :u16) (callback :addr) (userdata :addr))
  "sceNpMatching2RegisterSignalingCallback" :ret :i32 :args ((ctx-id :u16) (callback :addr) (userdata :addr))
  "sceNpMatching2SearchRoom" :ret :i32 :args ()
  "sceNpMatching2SendLobbyChatMessage" :ret :i32 :args ()
  "sceNpMatching2SendRoomChatMessage" :ret :i32 :args ()
  "sceNpMatching2SendRoomMessage" :ret :i32 :args ((ctx-id :u16) (request :addr) (request-opt :addr) (request-id :addr))
  "sceNpMatching2SetDefaultRequestOptParam" :ret :i32 :args ((ctx-id :u16) (request-opt :addr))
  "sceNpMatching2SetExtraInitParam" :ret :i32 :args ((param :addr))
  "sceNpMatching2SetLobbyMemberDataInternal" :ret :i32 :args ()
  "sceNpMatching2SetRoomDataExternal" :ret :i32 :args ((ctx-id :u16) (request :addr) (request-opt :addr) (request-id :addr))
  "sceNpMatching2SetRoomDataInternal" :ret :i32 :args ((ctx-id :u16) (request :addr) (request-opt :addr) (request-id :addr))
  "sceNpMatching2SetRoomDataInternalExt" :ret :i32 :args ()
  "sceNpMatching2SetRoomMemberDataInternal" :ret :i32 :args ()
  "sceNpMatching2SetSignalingOptParam" :ret :i32 :args ()
  "sceNpMatching2SetUserInfo" :ret :i32 :args ((ctx-id :u16) (request :addr) (request-opt :addr) (request-id :addr))
  "sceNpMatching2SignalingAbortConnection" :ret :i32 :args ()
  "sceNpMatching2SignalingCancelPeerNetInfo" :ret :i32 :args ()
  "sceNpMatching2SignalingEnableManualUdpMode" :ret :i32 :args ()
  "sceNpMatching2SignalingEstablishConnection" :ret :i32 :args ()
  "sceNpMatching2SignalingGetConnectionInfo" :ret :i32 :args ((ctx-id :u16) (room-id :u64) (member-id :u16) (info-type :i32) (info :addr))
  "sceNpMatching2SignalingGetConnectionInfoA" :ret :i32 :args ((ctx-id :u16) (room-id :u64) (member-id :u16) (info-type :i32) (info :addr))
  "sceNpMatching2SignalingGetConnectionStatus" :ret :i32 :args ((ctx-id :u16) (room-id :u64) (member-id :u16) (conn-status :addr) (peer-addr :addr) (peer-port :addr))
  "sceNpMatching2SignalingGetLocalNetInfo" :ret :i32 :args ((info :addr))
  "sceNpMatching2SignalingGetPeerNetInfo" :ret :i32 :args ()
  "sceNpMatching2SignalingGetPeerNetInfoResult" :ret :i32 :args ()
  "sceNpMatching2SignalingGetPingInfo" :ret :i32 :args ((ctx-id :u16) (request :addr) (request-opt :addr) (request-id :addr))
  "sceNpMatching2SignalingGetPort" :ret :i32 :args ((port :addr))
  "sceNpMatching2SignalingSetPort" :ret :i32 :args ((port :u16))
  "sceNpMatching2Terminate" :ret :i32 :args ())

(defhle-todo "libSceNpPartnerSubscription"
  "sceNpPartnerSubscriptionInitialize" :ret :i32 :args ()
  "sceNpPartnerSubscriptionTerminate" :ret :i32 :args ())

(defhle-todo "libSceNpParty"
  "sceNpPartyCheckCallback" :ret :i32 :args ()
  "sceNpPartyCreate" :ret :i32 :args ((user-id :i32) (param :addr))
  "sceNpPartyCreateA" :ret :i32 :args ((user-id :i32) (param :addr))
  "sceNpPartyGetId" :ret :i32 :args ((id :addr))
  "sceNpPartyGetMemberInfo" :ret :i32 :args ((a0 :u16) (member-info :addr))
  "sceNpPartyGetMemberInfoA" :ret :i32 :args ((a0 :u16) (member-info :addr))
  "sceNpPartyGetMemberSessionInfo" :ret :i32 :args ((a0 :u16) (member-game-session-info :addr))
  "sceNpPartyGetMemberVoiceInfo" :ret :i32 :args ((a0 :u16) (a1 :u16) (member-voice-state :addr))
  "sceNpPartyGetMembers" :ret :i32 :args ((member-list :addr))
  "sceNpPartyGetMembersA" :ret :i32 :args ((member-list :addr))
  "sceNpPartyGetState" :ret :i32 :args ((state :addr))
  "sceNpPartyGetStateAsUser" :ret :i32 :args ((user-id :i32) (state :addr))
  "sceNpPartyGetStateAsUserA" :ret :i32 :args ((user-id :i32) (state :addr))
  "sceNpPartyGetVoiceChatPriority" :ret :i32 :args ((priority :addr))
  "sceNpPartyInitialize" :ret :i32 :args ((param :addr))
  "sceNpPartyJoin"
  "sceNpPartyLeave" :ret :i32 :args ((user-id :u16) (param :addr))
  "sceNpPartyRegisterHandler" :ret :i32 :args ((handlers :addr) (userdata :addr))
  "sceNpPartyRegisterHandlerA" :ret :i32 :args ((handlers :addr) (a1 :addr))
  "sceNpPartyRegisterPrivateHandler" :ret :i32 :args ((handler :addr))
  "sceNpPartySendBinaryMessage" :ret :i32 :args ((send-params :addr))
  "sceNpPartySetVoiceChatPriority" :ret :i32 :args ((priority :i32))
  "sceNpPartyShowInvitationList" :ret :i32 :args ((user-id :u16) (param :addr))
  "sceNpPartyShowInvitationListA" :ret :i32 :args ((user-id :u16) (param :addr))
  "sceNpPartyTerminate" :ret :i32 :args ()
  "sceNpPartyUnregisterPrivateHandler" :ret :i32 :args ())

(defhle-todo "libSceNpRemotePlaySessionSignaling"
  "sceNpRemotePlaySessionSignalingAbortConnection" :ret :i32 :args ((context-id :u32))
  "sceNpRemotePlaySessionSignalingCreateJoinSession" :ret :i32 :args ((session-id :addr) (group-id :addr) (connection-id :addr))
  "sceNpRemotePlaySessionSignalingEstablishConnection" :ret :i32 :args ((context-id :u32) (value :u32))
  "sceNpRemotePlaySessionSignalingGetConnectionStatus" :ret :i32 :args ((context-id :u32) (connection-id :u32) (status :addr) (peer-address :addr) (peer-port :addr))
  "sceNpRemotePlaySessionSignalingGetCustomProperty" :ret :i32 :args ((context-id :u32) (property :addr))
  "sceNpRemotePlaySessionSignalingGetLocalNetInfo" :ret :i32 :args ((context-id :u32) (info :addr))
  "sceNpRemotePlaySessionSignalingGetMemoryInfo" :ret :i32 :args ((memory-info :addr))
  "sceNpRemotePlaySessionSignalingInitialize" :ret :i32 :args ((param :addr))
  "sceNpRemotePlaySessionSignalingJoinSession" :ret :i32 :args ((session-id :addr) (param :addr) (group-id :addr) (connection-id :addr))
  "sceNpRemotePlaySessionSignalingLeaveSession" :ret :i32 :args ((context-id :u32))
  "sceNpRemotePlaySessionSignalingManualUdpCreateJoinSession" :ret :i32 :args ((param :addr) (id :addr) (extra :addr))
  "sceNpRemotePlaySessionSignalingManualUdpJoinSession" :ret :i32 :args ((param :addr) (name-arg :addr) (id :addr) (extra :addr))
  "sceNpRemotePlaySessionSignalingSetCustomProperty" :ret :i32 :args ((context-id :u32) (property :addr) (previous :addr))
  "sceNpRemotePlaySessionSignalingTerminate" :ret :i32 :args ())

(defhle-todo "libSceNpScoreRanking"
  "sceNpScoreAbortRequest" :ret :i32 :args ((req-id :i32))
  "sceNpScoreCensorComment" :ret :i32 :args ((req-id :i32) (comment :addr) (option :addr))
  "sceNpScoreCensorCommentAsync" :ret :i32 :args ((req-id :i32) (comment :addr) (option :addr))
  "sceNpScoreChangeModeForOtherSaveDataOwners" :ret :i32 :args ((id :i32) (mode :u32))
  "sceNpScoreCreateNpTitleCtx" :ret :i32 :args ((service-label :u32) (self-np-id :addr))
  "sceNpScoreCreateNpTitleCtxA" :ret :i32 :args ((service-label :u32) (self-id :i32))
  "sceNpScoreCreateRequest" :ret :i32 :args ((title-ctx-id :i32))
  "sceNpScoreCreateTitleCtx" :ret :i32 :args ((title-id :addr) (title-secret :addr) (self-np-id :addr))
  "sceNpScoreDeleteNpTitleCtx" :ret :i32 :args ((title-ctx-id :i32))
  "sceNpScoreDeleteRequest" :ret :i32 :args ((req-id :i32))
  "sceNpScoreGetBoardInfo" :ret :i32 :args ((req-id :i32) (board-id :u32) (board-info :addr) (option :addr))
  "sceNpScoreGetBoardInfoAsync" :ret :i32 :args ((req-id :i32) (board-id :u32) (board-info :addr) (option :addr))
  "sceNpScoreGetFriendsRanking" :ret :i32 :args ((req-id :i32) (board-id :u32) (include-self :i32) (rank-array :addr) (rank-array-size :u64) (comment-array :addr) (comment-array-size :u64) (info-array :addr) (info-array-size :u64) (array-num :u64) (last-sort-date :addr) (total-record :addr) (option :addr))
  "sceNpScoreGetFriendsRankingA" :ret :i32 :args ((req-id :i32) (board-id :u32) (include-self :i32) (rank-array :addr) (rank-array-size :u64) (comment-array :addr) (comment-array-size :u64) (info-array :addr) (info-array-size :u64) (array-num :u64) (last-sort-date :addr) (total-record :addr) (option :addr))
  "sceNpScoreGetFriendsRankingAAsync" :ret :i32 :args ((req-id :i32) (board-id :u32) (include-self :i32) (rank-array :addr) (rank-array-size :u64) (comment-array :addr) (comment-array-size :u64) (info-array :addr) (info-array-size :u64) (array-num :u64) (last-sort-date :addr) (total-record :addr) (option :addr))
  "sceNpScoreGetFriendsRankingAsync" :ret :i32 :args ((req-id :i32) (board-id :u32) (include-self :i32) (rank-array :addr) (rank-array-size :u64) (comment-array :addr) (comment-array-size :u64) (info-array :addr) (info-array-size :u64) (array-num :u64) (last-sort-date :addr) (total-record :addr) (option :addr))
  "sceNpScoreGetFriendsRankingForCrossSave" :ret :i32 :args ((req-id :i32) (board-id :u32) (include-self :i32) (rank-array :addr) (rank-array-size :u64) (comment-array :addr) (comment-array-size :u64) (info-array :addr) (info-array-size :u64) (array-num :u64) (last-sort-date :addr) (total-record :addr) (option :addr))
  "sceNpScoreGetFriendsRankingForCrossSaveAsync" :ret :i32 :args ((req-id :i32) (board-id :u32) (include-self :i32) (rank-array :addr) (rank-array-size :u64) (comment-array :addr) (comment-array-size :u64) (info-array :addr) (info-array-size :u64) (array-num :u64) (last-sort-date :addr) (total-record :addr) (option :addr))
  "sceNpScoreGetGameData" :ret :i32 :args ((req-id :i32) (board-id :u32) (np-id :addr) (total-size :addr) (recv-size :u64) (data :addr) (option :addr))
  "sceNpScoreGetGameDataAsync" :ret :i32 :args ((req-id :i32) (board-id :u32) (np-id :addr) (total-size :addr) (recv-size :u64) (data :addr) (option :addr))
  "sceNpScoreGetGameDataByAccountId" :ret :i32 :args ((req-id :i32) (board-id :u32) (account-id :u64) (total-size :addr) (recv-size :u64) (data :addr) (option :addr))
  "sceNpScoreGetGameDataByAccountIdAsync" :ret :i32 :args ((req-id :i32) (board-id :u32) (account-id :u64) (total-size :addr) (recv-size :u64) (data :addr) (option :addr))
  "sceNpScoreGetRankingByAccountId" :ret :i32 :args ((req-id :i32) (board-id :u32) (account-id-array :addr) (account-id-array-size :u64) (rank-array :addr) (rank-array-size :u64) (comment-array :addr) (comment-array-size :u64) (info-array :addr) (info-array-size :u64) (array-num :u64) (last-sort-date :addr) (total-record :addr) (option :addr))
  "sceNpScoreGetRankingByAccountIdAsync" :ret :i32 :args ((req-id :i32) (board-id :u32) (account-id-array :addr) (account-id-array-size :u64) (rank-array :addr) (rank-array-size :u64) (comment-array :addr) (comment-array-size :u64) (info-array :addr) (info-array-size :u64) (array-num :u64) (last-sort-date :addr) (total-record :addr) (option :addr))
  "sceNpScoreGetRankingByAccountIdForCrossSave" :ret :i32 :args ((req-id :i32) (board-id :u32) (account-id-array :addr) (account-id-array-size :u64) (rank-array :addr) (rank-array-size :u64) (comment-array :addr) (comment-array-size :u64) (info-array :addr) (info-array-size :u64) (array-num :u64) (last-sort-date :addr) (total-record :addr) (option :addr))
  "sceNpScoreGetRankingByAccountIdForCrossSaveAsync" :ret :i32 :args ((req-id :i32) (board-id :u32) (account-id-array :addr) (account-id-array-size :u64) (rank-array :addr) (rank-array-size :u64) (comment-array :addr) (comment-array-size :u64) (info-array :addr) (info-array-size :u64) (array-num :u64) (last-sort-date :addr) (total-record :addr) (option :addr))
  "sceNpScoreGetRankingByAccountIdPcId" :ret :i32 :args ((req-id :i32) (board-id :u32) (id-array :addr) (id-array-size :u64) (rank-array :addr) (rank-array-size :u64) (comment-array :addr) (comment-array-size :u64) (info-array :addr) (info-array-size :u64) (array-num :u64) (last-sort-date :addr) (total-record :addr) (option :addr))
  "sceNpScoreGetRankingByAccountIdPcIdAsync" :ret :i32 :args ((req-id :i32) (board-id :u32) (id-array :addr) (id-array-size :u64) (rank-array :addr) (rank-array-size :u64) (comment-array :addr) (comment-array-size :u64) (info-array :addr) (info-array-size :u64) (array-num :u64) (last-sort-date :addr) (total-record :addr) (option :addr))
  "sceNpScoreGetRankingByAccountIdPcIdForCrossSave" :ret :i32 :args ((req-id :i32) (board-id :u32) (id-array :addr) (id-array-size :u64) (rank-array :addr) (rank-array-size :u64) (comment-array :addr) (comment-array-size :u64) (info-array :addr) (info-array-size :u64) (array-num :u64) (last-sort-date :addr) (total-record :addr) (option :addr))
  "sceNpScoreGetRankingByAccountIdPcIdForCrossSaveAsync" :ret :i32 :args ((req-id :i32) (board-id :u32) (id-array :addr) (id-array-size :u64) (rank-array :addr) (rank-array-size :u64) (comment-array :addr) (comment-array-size :u64) (info-array :addr) (info-array-size :u64) (array-num :u64) (last-sort-date :addr) (total-record :addr) (option :addr))
  "sceNpScoreGetRankingByNpId" :ret :i32 :args ((req-id :i32) (board-id :u32) (np-id-array :addr) (np-id-array-size :u64) (rank-array :addr) (rank-array-size :u64) (comment-array :addr) (comment-array-size :u64) (info-array :addr) (info-array-size :u64) (array-num :u64) (last-sort-date :addr) (total-record :addr) (option :addr))
  "sceNpScoreGetRankingByNpIdAsync" :ret :i32 :args ((req-id :i32) (board-id :u32) (np-id-array :addr) (np-id-array-size :u64) (rank-array :addr) (rank-array-size :u64) (comment-array :addr) (comment-array-size :u64) (info-array :addr) (info-array-size :u64) (array-num :u64) (last-sort-date :addr) (total-record :addr) (option :addr))
  "sceNpScoreGetRankingByNpIdPcId" :ret :i32 :args ((req-id :i32) (board-id :u32) (id-array :addr) (id-array-size :u64) (rank-array :addr) (rank-array-size :u64) (comment-array :addr) (comment-array-size :u64) (info-array :addr) (info-array-size :u64) (array-num :u64) (last-sort-date :addr) (total-record :addr) (option :addr))
  "sceNpScoreGetRankingByNpIdPcIdAsync" :ret :i32 :args ((req-id :i32) (board-id :u32) (id-array :addr) (id-array-size :u64) (rank-array :addr) (rank-array-size :u64) (comment-array :addr) (comment-array-size :u64) (info-array :addr) (info-array-size :u64) (array-num :u64) (last-sort-date :addr) (total-record :addr) (option :addr))
  "sceNpScoreGetRankingByRange" :ret :i32 :args ((req-id :i32) (board-id :u32) (start-serial-rank :u32) (rank-array :addr) (rank-array-size :u64) (comment-array :addr) (comment-array-size :u64) (info-array :addr) (info-array-size :u64) (array-num :u64) (last-sort-date :addr) (total-record :addr) (option :addr))
  "sceNpScoreGetRankingByRangeA" :ret :i32 :args ((req-id :i32) (board-id :u32) (start-serial-rank :u32) (rank-array :addr) (rank-array-size :u64) (comment-array :addr) (comment-array-size :u64) (info-array :addr) (info-array-size :u64) (array-num :u64) (last-sort-date :addr) (total-record :addr) (option :addr))
  "sceNpScoreGetRankingByRangeAAsync" :ret :i32 :args ((req-id :i32) (board-id :u32) (start-serial-rank :u32) (rank-array :addr) (rank-array-size :u64) (comment-array :addr) (comment-array-size :u64) (info-array :addr) (info-array-size :u64) (array-num :u64) (last-sort-date :addr) (total-record :addr) (option :addr))
  "sceNpScoreGetRankingByRangeAsync" :ret :i32 :args ((req-id :i32) (board-id :u32) (start-serial-rank :u32) (rank-array :addr) (rank-array-size :u64) (comment-array :addr) (comment-array-size :u64) (info-array :addr) (info-array-size :u64) (array-num :u64) (last-sort-date :addr) (total-record :addr) (option :addr))
  "sceNpScoreGetRankingByRangeForCrossSave" :ret :i32 :args ((req-id :i32) (board-id :u32) (start-serial-rank :u32) (rank-array :addr) (rank-array-size :u64) (comment-array :addr) (comment-array-size :u64) (info-array :addr) (info-array-size :u64) (array-num :u64) (last-sort-date :addr) (total-record :addr) (option :addr))
  "sceNpScoreGetRankingByRangeForCrossSaveAsync" :ret :i32 :args ((req-id :i32) (board-id :u32) (start-serial-rank :u32) (rank-array :addr) (rank-array-size :u64) (comment-array :addr) (comment-array-size :u64) (info-array :addr) (info-array-size :u64) (array-num :u64) (last-sort-date :addr) (total-record :addr) (option :addr))
  "sceNpScorePollAsync" :ret :i32 :args ((req-id :i32) (result :addr))
  "sceNpScoreRecordGameData" :ret :i32 :args ((req-id :i32) (board-id :u32) (score :i64) (total-size :u64) (send-size :u64) (data :addr) (option :addr))
  "sceNpScoreRecordGameDataAsync" :ret :i32 :args ((req-id :i32) (board-id :u32) (score :i64) (total-size :u64) (send-size :u64) (data :addr) (option :addr))
  "sceNpScoreRecordScore" :ret :i32 :args ((req-id :i32) (board-id :u32) (score :i64) (score-comment :addr) (game-info :addr) (tmp-rank :addr) (compare-date :addr) (option :addr))
  "sceNpScoreRecordScoreAsync" :ret :i32 :args ((req-id :i32) (board-id :u32) (score :i64) (score-comment :addr) (game-info :addr) (tmp-rank :addr) (compare-date :addr) (option :addr))
  "sceNpScoreSanitizeComment" :ret :i32 :args ((req-id :i32) (comment :addr) (sanitized-comment :addr) (option :addr))
  "sceNpScoreSanitizeCommentAsync" :ret :i32 :args ((req-id :i32) (comment :addr) (sanitized-comment :addr) (option :addr))
  "sceNpScoreSetPlayerCharacterId" :ret :i32 :args ((ctx-id :i32) (pc-id :i32))
  "sceNpScoreSetThreadParam" :ret :i32 :args ((thread-priority :i32) (cpu-affinity-mask :u64))
  "sceNpScoreSetTimeout" :ret :i32 :args ((id :i32) (resolve-retry :i32) (resolve-timeout :i32) (conn-timeout :i32) (send-timeout :i32) (recv-timeout :i32))
  "sceNpScoreWaitAsync" :ret :i32 :args ((req-id :i32) (result :addr)))

(defhle-todo "libSceNpSessionSignaling"
  "sceNpSessionSignalingCreateContext" :ret :i32 :args ((param :addr) (context-id :addr))
  "sceNpSessionSignalingCreateJoinActivate" :ret :i32 :args ((session-id :addr) (group-id :addr) (connection-id :addr))
  "sceNpSessionSignalingGetConnectionFromNetAddress" :ret :i32 :args ((context-id :u32) (address :u32) (port :u16) (connection-id :addr))
  "sceNpSessionSignalingGetConnectionFromNetAddress2" :ret :i32 :args ((context-id :u32) (group-id :u32) (address :u32) (port :u16) (connection-id :addr))
  "sceNpSessionSignalingGetConnectionFromPeerAddress" :ret :i32 :args ((context-id :u32) (peer-address :addr) (connection-id :addr))
  "sceNpSessionSignalingGetConnectionFromPeerAddress2" :ret :i32 :args ((context-id :u32) (group-id :u32) (peer-address :addr) (connection-id :addr))
  "sceNpSessionSignalingGetConnectionStatistics" :ret :i32 :args ((statistics :addr))
  "sceNpSessionSignalingGetCustomProperty" :ret :i32 :args ((context-id :u32) (property :addr))
  "sceNpSessionSignalingGetGroupFromPeerAddress" :ret :i32 :args ((context-id :u32) (peer-address :addr) (group-id :addr))
  "sceNpSessionSignalingGetGroupFromSessionId" :ret :i32 :args ((context-id :u32) (session-id :addr) (group-id :addr))
  "sceNpSessionSignalingGetGroupInfo" :ret :i32 :args ((context-id :u32) (group-id :u32) (group-info :addr))
  "sceNpSessionSignalingGetMemoryInfo" :ret :i32 :args ((memory-info :addr))
  "sceNpSessionSignalingInitializeWithPort" :ret :i32 :args ((param :addr) (port :u32) (reserved :u32))
  "sceNpSessionSignalingJoinActivate" :ret :i32 :args ((session-id :addr) (param :addr) (group-id :addr) (connection-id :addr))
  "sceNpSessionSignalingManualUdpAbortConnection" :ret :i32 :args ((context-id :u32))
  "sceNpSessionSignalingManualUdpCreateJoin" :ret :i32 :args ((param :addr) (id :addr) (extra :addr))
  "sceNpSessionSignalingManualUdpEstablishConnection" :ret :i32 :args ((context-id :u32) (value :u32))
  "sceNpSessionSignalingManualUdpJoin" :ret :i32 :args ((param :addr) (name-arg :addr) (id :addr) (extra :addr))
  "sceNpSessionSignalingRegisterInternalCallback" :ret :i32 :args ((context-id :u32) (callback :addr) (user-data :addr))
  "sceNpSessionSignalingSetCustomProperty" :ret :i32 :args ((context-id :u32) (property :addr) (previous :addr)))

(defhle-todo "libSceNpSessionSignalingCrossplay"
  "#2nvt1vCR3qo" "#GMGOCumydk0" "#LfFgtyCjdbs" "#SPHdC4zuXfY" "#eGv1EEmON+A" "#wypjyjGWaLM"
  "sceNpSessionSignalingCrossplayCreateContext" :ret :i32 :args ()
  "sceNpSessionSignalingCrossplayDestroyContext" :ret :i32 :args ()
  "sceNpSessionSignalingCrossplayGetMemoryInfo" :ret :i32 :args ((info :addr))
  "sceNpSessionSignalingCrossplayInitialize" :ret :i32 :args ((parameter :addr))
  "sceNpSessionSignalingCrossplayTerminate" :ret :i32 :args ()
  "sceNpSessionSignalingCrossplayUnknown00" :ret :i32 :args ()
  "sceNpSessionSignalingCrossplayUnknown01" :ret :i32 :args ()
  "sceNpSessionSignalingCrossplayUnknown02" :ret :i32 :args ((argument1 :u64) (argument2 :addr) (argument3 :u64) (argument4 :addr) (argument5 :addr))
  "sceNpSessionSignalingCrossplayUnknown03" :ret :i32 :args ()
  "sceNpSessionSignalingCrossplayUnknown04" :ret :i32 :args ()
  "sceNpSessionSignalingCrossplayUnknown05" :ret :i32 :args ())

(defhle-todo "libSceNpSignaling"
  "sceNpSignalingActivateConnection" :ret :i32 :args ((ctx-id :i32) (peer-np-id :addr) (out-conn-id :addr))
  "sceNpSignalingActivateConnectionA" :ret :i32 :args ((ctx-id :i32) (peer-addr :addr) (out-conn-id :addr))
  "sceNpSignalingCancelPeerNetInfo" :ret :i32 :args ((ctx-id :i32) (req-id :i32))
  "sceNpSignalingCreateContext" :ret :i32 :args ((np-id :addr) (callback :addr) (callback-arg :addr) (out-context-id :addr))
  "sceNpSignalingCreateContextA" :ret :i32 :args ((user-id :i32) (callback :addr) (callback-arg :addr) (out-context-id :addr))
  "sceNpSignalingDeactivateConnection" :ret :i32 :args ((ctx-id :i32) (conn-id :i32))
  "sceNpSignalingDeleteContext" :ret :i32 :args ((ctx-id :i32))
  "sceNpSignalingGetConnectionFromNpId" :ret :i32 :args ((ctx-id :i32) (peer-np-id :addr) (out-conn-id :addr))
  "sceNpSignalingGetConnectionFromPeerAddress" :ret :i32 :args ((ctx-id :i32) (peer-addr :u32) (peer-port :u16) (out-conn-id :addr))
  "sceNpSignalingGetConnectionFromPeerAddressA" :ret :i32 :args ((ctx-id :i32) (peer-addr :addr) (out-conn-id :addr))
  "sceNpSignalingGetConnectionInfo" :ret :i32 :args ((ctx-id :i32) (conn-id :i32) (info-code :i32) (out-info :addr))
  "sceNpSignalingGetConnectionInfoA" :ret :i32 :args ((ctx-id :i32) (conn-id :i32) (info-code :i32) (out-info :addr))
  "sceNpSignalingGetConnectionStatistics" :ret :i32 :args ((stats :addr))
  "sceNpSignalingGetConnectionStatus" :ret :i32 :args ((ctx-id :i32) (conn-id :i32) (out-status :addr) (out-peer-addr :addr) (out-peer-port :addr))
  "sceNpSignalingGetContextOption" :ret :i32 :args ((ctx-id :i32) (option-id :i32) (out-option-value :addr))
  "sceNpSignalingGetLocalNetInfo" :ret :i32 :args ((ctx-id :i32) (info :addr))
  "sceNpSignalingGetMemoryInfo" :ret :i32 :args ((info :addr))
  "sceNpSignalingGetPeerNetInfo" :ret :i32 :args ((ctx-id :i32) (peer-np-id :addr) (out-req-id :addr))
  "sceNpSignalingGetPeerNetInfoA" :ret :i32 :args ((ctx-id :i32) (peer-account :addr) (out-req-id :addr))
  "sceNpSignalingGetPeerNetInfoResult" :ret :i32 :args ((ctx-id :i32) (conn-id :i32) (peer-net-info :addr))
  "sceNpSignalingInitialize" :ret :i32 :args ((memory-size :i64) (thread-priority :i32) (cpu-affinity-mask :i32) (thread-stack-size :i64))
  "sceNpSignalingSetContextOption" :ret :i32 :args ((ctx-id :i32) (option-id :i32) (option-value :i32))
  "sceNpSignalingTerminate" :ret :i32 :args ()
  "sceNpSignalingTerminateConnection" :ret :i32 :args ((ctx-id :i32) (conn-id :i32)))

(defhle-todo "libSceNpSns"
  "sceNpSnsFacebookAbortRequest" :ret :i32 :args ()
  "sceNpSnsIntAbortRequest" :ret :i32 :args ()
  "sceNpSnsIntCreateRequest" :ret :i32 :args ()
  "sceNpSnsIntDeleteRequest" :ret :i32 :args ()
  "sceNpSnsIntFbGetGameAccessToken" :ret :i32 :args ()
  "sceNpSnsIntFbGetGameAccessTokenAllowed" :ret :i32 :args ()
  "sceNpSnsIntFbGetSystemAccessToken" :ret :i32 :args ()
  "sceNpSnsIntFbGetTitleInfo" :ret :i32 :args ()
  "sceNpSnsIntLinkedStatus" :ret :i32 :args ()
  "sceNpSnsIntTwGetSystemAccessToken" :ret :i32 :args ()
  "sceNpSnsIntUnlink" :ret :i32 :args ()
  "sceNpSnsIntYtGetAccessToken" :ret :i32 :args ()
  "sceNpSnsIntYtRefreshMasterToken" :ret :i32 :args ()
  "sceNpSnsTwitchAbortRequest" :ret :i32 :args ()
  "sceNpSnsTwitchCreateRequest" :ret :i32 :args ()
  "sceNpSnsTwitchDeleteRequest" :ret :i32 :args ()
  "sceNpSnsTwitchGetAccessToken" :ret :i32 :args ()
  "sceNpSnsYouTubeAbortRequest" :ret :i32 :args ()
  "sceNpSnsYouTubeCreateRequest" :ret :i32 :args ()
  "sceNpSnsYouTubeDeleteRequest" :ret :i32 :args ()
  "sceNpSnsYouTubeGetAccessToken" :ret :i32 :args ())

(defhle-todo "libSceNpSnsFacebookDialog"
  "sceNpSnsFacebookDialogClose" :ret :i32 :args ()
  "sceNpSnsFacebookDialogGetResult" :ret :i32 :args ((result :addr))
  "sceNpSnsFacebookDialogGetStatus" :ret :i32 :args ()
  "sceNpSnsFacebookDialogInitialize" :ret :i32 :args ()
  "sceNpSnsFacebookDialogOpen" :ret :i32 :args ((param :addr))
  "sceNpSnsFacebookDialogTerminate" :ret :i32 :args ()
  "sceNpSnsFacebookDialogUpdateStatus" :ret :i32 :args ())

(defhle-todo "libSceNpSnsYouTubeDialog"
  "sceNpSnsYouTubeDialogClose" :ret :i32 :args ()
  "sceNpSnsYouTubeDialogGetResult" :ret :i32 :args ((result :addr))
  "sceNpSnsYouTubeDialogGetStatus" :ret :i32 :args ()
  "sceNpSnsYouTubeDialogInitialize" :ret :i32 :args ()
  "sceNpSnsYouTubeDialogOpen" :ret :i32 :args ((param :addr))
  "sceNpSnsYouTubeDialogTerminate" :ret :i32 :args ()
  "sceNpSnsYouTubeDialogUpdateStatus" :ret :i32 :args ())

(defhle-todo "libSceNpSpeechToText"
  "sceNpSpeechToTextCreateContext" :ret :i32 :args ()
  "sceNpSpeechToTextDestroyContext" :ret :i32 :args ()
  "sceNpSpeechToTextGetEvent" :ret :i32 :args ()
  "sceNpSpeechToTextInitialize" :ret :i32 :args ((param :addr))
  "sceNpSpeechToTextStart" :ret :i32 :args ()
  "sceNpSpeechToTextStop" :ret :i32 :args ()
  "sceNpSpeechToTextTerminate" :ret :i32 :args ())

(defhle-todo "libSceNpTcs"
  "sceNpTcsIntAbortRequest" :ret :i32 :args ()
  "sceNpTcsIntCreateContext" :ret :i32 :args ()
  "sceNpTcsIntCreateRequest" :ret :i32 :args ()
  "sceNpTcsIntDestroyContext" :ret :i32 :args ()
  "sceNpTcsIntDestroyRequest" :ret :i32 :args ()
  "sceNpTcsIntDownloadData" :ret :i32 :args ()
  "sceNpTcsIntUploadDataToNewSlot" :ret :i32 :args ()
  "sceNpTcsIntUploadDataToNewSlotAbort" :ret :i32 :args ()
  "sceNpTcsIntUploadDataToNewSlotBegin" :ret :i32 :args ()
  "sceNpTcsIntUploadDataToNewSlotEnd" :ret :i32 :args ()
  "sceNpTcsIntUploadDataToNewSlotWrite" :ret :i32 :args ())

(defhle-todo "libSceNpTextToSpeech"
  "#-wGjkwcjXWs" :ret :i32 :args ()
  "#APYz0RAIugo" :ret :i32 :args ()
  "#Fp7i5mx3JWM" :ret :i32 :args ()
  "#i3MidGD-Zfk" :ret :i32 :args ()
  "#oIMRm6q4pUM" :ret :i32 :args ()
  "#rIXr2WILhUE" :ret :i32 :args ()
  "sceNpTextToSpeechCreateContext" :ret :i32 :args ()
  "sceNpTextToSpeechDestroyContext" :ret :i32 :args ()
  "sceNpTextToSpeechGetEvent" :ret :i32 :args ()
  "sceNpTextToSpeechInitialize" :ret :i32 :args ((param :addr))
  "sceNpTextToSpeechTerminate" :ret :i32 :args ())

(defhle-todo "libSceNpTrophy"
  "#+O9vU1CpGZA" :ret :bool :args ((result :i32))
  "#+not13BEdVI" :ret :bool :args ((result :i32))
  "#FJZW2oHUHFk" :ret :bool :args ((result :i32))
  "#bGnKq23jqek" :ret :i32 :args ()
  "#lX611WLCvX0" :ret :i32 :args ()
  "#n4AHGHb-pfY" :ret :bool :args ((result :i32))
  "sceNpTrophyAbortHandle" :ret :i32 :args ((handle :i32))
  "sceNpTrophyCaptureScreenshot" :ret :i32 :args ()
  "sceNpTrophyConfigGetTrophyDetails" :ret :i32 :args ()
  "sceNpTrophyConfigGetTrophyFlagArray" :ret :i32 :args ()
  "sceNpTrophyConfigGetTrophyGroupArray" :ret :i32 :args ()
  "sceNpTrophyConfigGetTrophyGroupDetails" :ret :i32 :args ()
  "sceNpTrophyConfigGetTrophySetInfo" :ret :i32 :args ()
  "sceNpTrophyConfigGetTrophySetInfoInGroup" :ret :i32 :args ()
  "sceNpTrophyConfigGetTrophySetVersion" :ret :i32 :args ()
  "sceNpTrophyConfigGetTrophyTitleDetails" :ret :i32 :args ()
  "sceNpTrophyConfigHasGroupFeature" :ret :i32 :args ((config :addr))
  "sceNpTrophyCreateContext" :ret :i32 :args ((context :addr) (user-id :i32) (service-label :u32) (options :u64))
  "sceNpTrophyCreateHandle" :ret :i32 :args ((handle :addr))
  "sceNpTrophyDestroyContext" :ret :i32 :args ((context :i32))
  "sceNpTrophyDestroyHandle" :ret :i32 :args ((handle :i32))
  "sceNpTrophyGetGameIcon" :ret :i32 :args ((context-id :i32) (handle :i32) (buffer :addr) (size :addr))
  "sceNpTrophyGetGameInfo" :ret :i32 :args ((context-id :i32) (handle :i32) (details :addr) (data :addr))
  "sceNpTrophyGetGroupIcon" :ret :i32 :args ((context-id :i32) (handle :i32) (group-id :i32) (buffer :addr) (size :addr))
  "sceNpTrophyGetGroupInfo" :ret :i32 :args ((context-id :i32) (handle :i32) (group-id :i32) (details :addr) (data :addr))
  "sceNpTrophyGetTrophyIcon" :ret :i32 :args ((context-id :i32) (handle :i32) (trophy-id :i32) (buffer :addr) (size :addr))
  "sceNpTrophyGetTrophyInfo" :ret :i32 :args ((context-id :i32) (handle :i32) (trophy-id :i32) (details :addr) (data :addr))
  "sceNpTrophyGetTrophyUnlockState" :ret :i32 :args ((context-id :i32) (handle :i32) (flags :addr) (count :addr))
  "sceNpTrophyGroupArrayGetNum" :ret :i32 :args ((group-array :addr))
  "sceNpTrophyIntAbortHandle" :ret :i32 :args ()
  "sceNpTrophyIntCheckNetSyncTitles" :ret :i32 :args ()
  "sceNpTrophyIntCreateHandle" :ret :i32 :args ()
  "sceNpTrophyIntDestroyHandle" :ret :i32 :args ()
  "sceNpTrophyIntGetLocalTrophySummary" :ret :i32 :args ()
  "sceNpTrophyIntGetProgress" :ret :i32 :args ()
  "sceNpTrophyIntGetRunningTitle" :ret :i32 :args ()
  "sceNpTrophyIntGetRunningTitles" :ret :i32 :args ()
  "sceNpTrophyIntGetTrpIconByUri" :ret :i32 :args ()
  "sceNpTrophyIntNetSyncTitle" :ret :i32 :args ()
  "sceNpTrophyIntNetSyncTitles" :ret :i32 :args ()
  "sceNpTrophyNumInfoGetTotal" :ret :i32 :args ((num-info :addr))
  "sceNpTrophyRegisterContext" :ret :i32 :args ((context-id :i32) (handle :i32) (options :u64))
  "sceNpTrophySetInfoGetTrophyFlagArray" :ret :i32 :args ((set-info :addr) (flag-array :addr))
  "sceNpTrophySetInfoGetTrophyNum" :ret :i32 :args ((set-info :addr))
  "sceNpTrophyShowTrophyList" :ret :i32 :args ((context-id :i32) (handle :i32))
  "sceNpTrophySystemAbortHandle" :ret :i32 :args ()
  "sceNpTrophySystemBuildGroupIconUri" :ret :i32 :args ()
  "sceNpTrophySystemBuildNetTrophyIconUri" :ret :i32 :args ()
  "sceNpTrophySystemBuildTitleIconUri" :ret :i32 :args ()
  "sceNpTrophySystemBuildTrophyIconUri" :ret :i32 :args ()
  "sceNpTrophySystemCheckCallback" :ret :i32 :args ()
  "sceNpTrophySystemCheckNetSyncTitles" :ret :i32 :args ()
  "sceNpTrophySystemCheckRecoveryRequired" :ret :i32 :args ()
  "sceNpTrophySystemCloseStorage" :ret :i32 :args ()
  "sceNpTrophySystemCreateContext" :ret :i32 :args ()
  "sceNpTrophySystemCreateHandle" :ret :i32 :args ()
  "sceNpTrophySystemDbgCtl" :ret :i32 :args ()
  "sceNpTrophySystemDebugLockTrophy" :ret :i32 :args ()
  "sceNpTrophySystemDebugUnlockTrophy" :ret :i32 :args ()
  "sceNpTrophySystemDestroyContext" :ret :i32 :args ()
  "sceNpTrophySystemDestroyHandle" :ret :i32 :args ()
  "sceNpTrophySystemDestroyTrophyConfig" :ret :i32 :args ()
  "sceNpTrophySystemGetDbgParam" :ret :i32 :args ()
  "sceNpTrophySystemGetDbgParamInt" :ret :i32 :args ()
  "sceNpTrophySystemGetGroupIcon" :ret :i32 :args ()
  "sceNpTrophySystemGetLocalTrophySummary" :ret :i32 :args ()
  "sceNpTrophySystemGetNextTitleFileEntryStatus" :ret :i32 :args ()
  "sceNpTrophySystemGetProgress" :ret :i32 :args ()
  "sceNpTrophySystemGetTitleFileStatus" :ret :i32 :args ()
  "sceNpTrophySystemGetTitleIcon" :ret :i32 :args ()
  "sceNpTrophySystemGetTitleSyncStatus" :ret :i32 :args ()
  "sceNpTrophySystemGetTrophyConfig" :ret :i32 :args ()
  "sceNpTrophySystemGetTrophyData" :ret :i32 :args ()
  "sceNpTrophySystemGetTrophyGroupData" :ret :i32 :args ()
  "sceNpTrophySystemGetTrophyIcon" :ret :i32 :args ()
  "sceNpTrophySystemGetTrophyTitleData" :ret :i32 :args ()
  "sceNpTrophySystemGetUserFileInfo" :ret :i32 :args ()
  "sceNpTrophySystemGetUserFileStatus" :ret :i32 :args ()
  "sceNpTrophySystemIsServerAvailable" :ret :i32 :args ()
  "sceNpTrophySystemNetSyncTitle" :ret :i32 :args ()
  "sceNpTrophySystemNetSyncTitles" :ret :i32 :args ()
  "sceNpTrophySystemOpenStorage" :ret :i32 :args ()
  "sceNpTrophySystemPerformRecovery" :ret :i32 :args ()
  "sceNpTrophySystemRegisterTitleSyncedCallback" :ret :i32 :args ()
  "sceNpTrophySystemRegisterTitleUpdateCallback" :ret :i32 :args ()
  "sceNpTrophySystemRemoveAll" :ret :i32 :args ()
  "sceNpTrophySystemRemoveTitleData" :ret :i32 :args ()
  "sceNpTrophySystemRemoveUserData" :ret :i32 :args ()
  "sceNpTrophySystemSetDbgParam" :ret :i32 :args ()
  "sceNpTrophySystemSetDbgParamInt" :ret :i32 :args ()
  "sceNpTrophySystemUnregisterTitleSyncedCallback" :ret :i32 :args ()
  "sceNpTrophySystemUnregisterTitleUpdateCallback" :ret :i32 :args ()
  "sceNpTrophySystemWrapDebugLockTrophy" :ret :i32 :args ()
  "sceNpTrophySystemWrapDebugUnlockTrophy" :ret :i32 :args ()
  "sceNpTrophySystemWrapGetGroupData" :ret :i32 :args ()
  "sceNpTrophySystemWrapGetGroupDataArray" :ret :i32 :args ()
  "sceNpTrophySystemWrapGetGroupDetails" :ret :i32 :args ()
  "sceNpTrophySystemWrapGetGroupDetailsArray" :ret :i32 :args ()
  "sceNpTrophySystemWrapGetPlayedTrophyTitles" :ret :i32 :args ()
  "sceNpTrophySystemWrapGetTitleData" :ret :i32 :args ()
  "sceNpTrophySystemWrapGetTitleDetails" :ret :i32 :args ()
  "sceNpTrophySystemWrapGetTrophyData" :ret :i32 :args ()
  "sceNpTrophySystemWrapGetTrophyDataArray" :ret :i32 :args ()
  "sceNpTrophySystemWrapGetTrophyDetails" :ret :i32 :args ()
  "sceNpTrophySystemWrapGetTrophyDetailsArray" :ret :i32 :args ()
  "sceNpTrophySystemWrapGetTrophyTitleIdsByNpTitleId" :ret :i32 :args ()
  "sceNpTrophySystemWrapRemoveAll" :ret :i32 :args ()
  "sceNpTrophySystemWrapRemoveTitleData" :ret :i32 :args ()
  "sceNpTrophySystemWrapRemoveUserData" :ret :i32 :args ()
  "sceNpTrophyUnlockTrophy" :ret :i32 :args ((context-id :i32) (handle :i32) (trophy-id :i32) (platinum-id :addr)))

(defhle-todo "libSceNpTrophy2"
  "#1nbnAo-VuLw" :ret :i32 :args ()
  "#cKAQ579AuCc" :ret :i32 :args ()
  "sceNpTrophy2SystemAbortHandle" :ret :i32 :args ()
  "sceNpTrophy2SystemBuildBgImageIconUri" :ret :i32 :args ()
  "sceNpTrophy2SystemBuildGroupIconUri" :ret :i32 :args ()
  "sceNpTrophy2SystemBuildRewardIconUri" :ret :i32 :args ()
  "sceNpTrophy2SystemBuildTitleIconUri" :ret :i32 :args ()
  "sceNpTrophy2SystemBuildTrophyIconUri" :ret :i32 :args ()
  "sceNpTrophy2SystemCheckCallback" :ret :i32 :args ()
  "sceNpTrophy2SystemCheckNetSyncTitles" :ret :i32 :args ()
  "sceNpTrophy2SystemCreateContext" :ret :i32 :args ()
  "sceNpTrophy2SystemCreateHandle" :ret :i32 :args ()
  "sceNpTrophy2SystemDbgCtl" :ret :i32 :args ()
  "sceNpTrophy2SystemDebugLockTrophy" :ret :i32 :args ()
  "sceNpTrophy2SystemDebugUnlockTrophy" :ret :i32 :args ()
  "sceNpTrophy2SystemDestroyContext" :ret :i32 :args ()
  "sceNpTrophy2SystemDestroyHandle" :ret :i32 :args ()
  "sceNpTrophy2SystemGetDbgParam" :ret :i32 :args ()
  "sceNpTrophy2SystemGetTrophyConf" :ret :i32 :args ()
  "sceNpTrophy2SystemGetTrophyData" :ret :i32 :args ()
  "sceNpTrophy2SystemGetTrophyDetails" :ret :i32 :args ()
  "sceNpTrophy2SystemGetTrophyGroupConf" :ret :i32 :args ()
  "sceNpTrophy2SystemGetTrophyGroupData" :ret :i32 :args ()
  "sceNpTrophy2SystemGetTrophyGroupDetails" :ret :i32 :args ()
  "sceNpTrophy2SystemGetTrophySetArray" :ret :i32 :args ()
  "sceNpTrophy2SystemGetTrophyTitleConf" :ret :i32 :args ()
  "sceNpTrophy2SystemGetTrophyTitleData" :ret :i32 :args ()
  "sceNpTrophy2SystemGetTrophyTitleDetails" :ret :i32 :args ()
  "sceNpTrophy2SystemGetTrpIconByUri" :ret :i32 :args ()
  "sceNpTrophy2SystemIsServerAvailable" :ret :i32 :args ()
  "sceNpTrophy2SystemListAllTitles" :ret :i32 :args ()
  "sceNpTrophy2SystemListPlayedTitles" :ret :i32 :args ()
  "sceNpTrophy2SystemListTitlesByNpTitleId" :ret :i32 :args ()
  "sceNpTrophy2SystemNetSyncTitles" :ret :i32 :args ()
  "sceNpTrophy2SystemRegisterTitleSyncedCallback" :ret :i32 :args ()
  "sceNpTrophy2SystemRegisterTitleUpdateCallback" :ret :i32 :args ()
  "sceNpTrophy2SystemRemoveAll" :ret :i32 :args ()
  "sceNpTrophy2SystemRemoveTitleData" :ret :i32 :args ()
  "sceNpTrophy2SystemRemoveUserData" :ret :i32 :args ()
  "sceNpTrophy2SystemRemoveUserDataWithServerData" :ret :i32 :args ()
  "sceNpTrophy2SystemSetDbgParam" :ret :i32 :args ()
  "sceNpTrophy2SystemUnregisterTitleSyncedCallback" :ret :i32 :args ()
  "sceNpTrophy2SystemUnregisterTitleUpdateCallback" :ret :i32 :args ())

(defhle-todo "libSceNpTus"
  "sceNpTssCreateNpTitleCtx" :ret :i32 :args ((service-label :u32) (np-id :addr))
  "sceNpTssCreateNpTitleCtxA" :ret :i32 :args ((service-label :u32) (user-id :i32))
  "sceNpTssGetData" :ret :i32 :args ((req-id :i32) (slot-id :i32) (data-status :addr) (data-status-size :u64) (data :addr) (recv-size :u64) (option :addr))
  "sceNpTssGetDataAsync" :ret :i32 :args ((req-id :i32) (slot-id :i32) (data-status :addr) (data-status-size :u64) (data :addr) (recv-size :u64) (option :addr))
  "sceNpTssGetSmallStorage" :ret :i32 :args ((req-id :i32) (data :addr) (max-size :u64) (content-length :addr) (option :addr))
  "sceNpTssGetSmallStorageAsync" :ret :i32 :args ((req-id :i32) (data :addr) (max-size :u64) (content-length :addr) (option :addr))
  "sceNpTssGetStorage" :ret :i32 :args ((req-id :i32) (slot :i32) (data :addr) (max-size :u64) (content-length :addr) (option :addr))
  "sceNpTssGetStorageAsync" :ret :i32 :args ((req-id :i32) (slot :i32) (data :addr) (max-size :u64) (content-length :addr) (option :addr))
  "sceNpTusAbortRequest" :ret :i32 :args ((req-id :i32))
  "sceNpTusAddAndGetVariable" :ret :i32 :args ((req-id :i32) (target-np-id :addr) (slot-id :i32) (in-variable :i64) (is-last-changed-author :addr) (is-last-changed-date :addr) (out-variable :addr) (out-variable-size :u64) (option :addr))
  "sceNpTusAddAndGetVariableA" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-id :i32) (in-variable :i64) (is-last-changed-author :addr) (is-last-changed-date :addr) (out-variable :addr) (out-variable-size :u64) (option :addr))
  "sceNpTusAddAndGetVariableAAsync" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-id :i32) (in-variable :i64) (is-last-changed-author :addr) (is-last-changed-date :addr) (out-variable :addr) (out-variable-size :u64) (option :addr))
  "sceNpTusAddAndGetVariableAVUser" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-id :i32) (in-variable :i64) (is-last-changed-author :addr) (is-last-changed-date :addr) (out-variable :addr) (out-variable-size :u64) (option :addr))
  "sceNpTusAddAndGetVariableAVUserAsync" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-id :i32) (in-variable :i64) (is-last-changed-author :addr) (is-last-changed-date :addr) (out-variable :addr) (out-variable-size :u64) (option :addr))
  "sceNpTusAddAndGetVariableAsync" :ret :i32 :args ((req-id :i32) (target-np-id :addr) (slot-id :i32) (in-variable :i64) (is-last-changed-author :addr) (is-last-changed-date :addr) (out-variable :addr) (out-variable-size :u64) (option :addr))
  "sceNpTusAddAndGetVariableForCrossSave" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-id :i32) (in-variable :i64) (is-last-changed-author :addr) (is-last-changed-date :addr) (out-variable :addr) (out-variable-size :u64) (option :addr))
  "sceNpTusAddAndGetVariableForCrossSaveAsync" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-id :i32) (in-variable :i64) (is-last-changed-author :addr) (is-last-changed-date :addr) (out-variable :addr) (out-variable-size :u64) (option :addr))
  "sceNpTusAddAndGetVariableForCrossSaveVUser" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-id :i32) (in-variable :i64) (is-last-changed-author :addr) (is-last-changed-date :addr) (out-variable :addr) (out-variable-size :u64) (option :addr))
  "sceNpTusAddAndGetVariableForCrossSaveVUserAsync" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-id :i32) (in-variable :i64) (is-last-changed-author :addr) (is-last-changed-date :addr) (out-variable :addr) (out-variable-size :u64) (option :addr))
  "sceNpTusAddAndGetVariableVUser" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-id :i32) (in-variable :i64) (is-last-changed-author :addr) (is-last-changed-date :addr) (out-variable :addr) (out-variable-size :u64) (option :addr))
  "sceNpTusAddAndGetVariableVUserAsync" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-id :i32) (in-variable :i64) (is-last-changed-author :addr) (is-last-changed-date :addr) (out-variable :addr) (out-variable-size :u64) (option :addr))
  "sceNpTusChangeModeForOtherSaveDataOwners" :ret :i32 :args ((id :i32) (mode :u32))
  "sceNpTusCreateNpTitleCtx" :ret :i32 :args ((service-label :u32) (np-id :addr))
  "sceNpTusCreateNpTitleCtxA" :ret :i32 :args ((service-label :u32) (user-id :i32))
  "sceNpTusCreateRequest" :ret :i32 :args ((title-ctx-id :i32))
  "sceNpTusCreateTitleCtx" :ret :i32 :args ((title-id :addr) (title-secret :addr) (self-np-id :addr))
  "sceNpTusDeleteMultiSlotData" :ret :i32 :args ((req-id :i32) (target-np-id :addr) (slot-ids :addr) (array-len :i32) (option :addr))
  "sceNpTusDeleteMultiSlotDataA" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-ids :addr) (array-len :i32) (option :addr))
  "sceNpTusDeleteMultiSlotDataAAsync" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-ids :addr) (array-len :i32) (option :addr))
  "sceNpTusDeleteMultiSlotDataAsync" :ret :i32 :args ((req-id :i32) (target-np-id :addr) (slot-ids :addr) (array-len :i32) (option :addr))
  "sceNpTusDeleteMultiSlotDataVUser" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-ids :addr) (array-len :i32) (option :addr))
  "sceNpTusDeleteMultiSlotDataVUserAsync" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-ids :addr) (array-len :i32) (option :addr))
  "sceNpTusDeleteMultiSlotVariable" :ret :i32 :args ((req-id :i32) (target-np-id :addr) (slot-ids :addr) (array-len :i32) (option :addr))
  "sceNpTusDeleteMultiSlotVariableA" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-ids :addr) (array-len :i32) (option :addr))
  "sceNpTusDeleteMultiSlotVariableAAsync" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-ids :addr) (array-len :i32) (option :addr))
  "sceNpTusDeleteMultiSlotVariableAsync" :ret :i32 :args ((req-id :i32) (target-np-id :addr) (slot-ids :addr) (array-len :i32) (option :addr))
  "sceNpTusDeleteMultiSlotVariableVUser" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-ids :addr) (array-len :i32) (option :addr))
  "sceNpTusDeleteMultiSlotVariableVUserAsync" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-ids :addr) (array-len :i32) (option :addr))
  "sceNpTusDeleteNpTitleCtx" :ret :i32 :args ((title-ctx-id :i32))
  "sceNpTusDeleteRequest" :ret :i32 :args ((req-id :i32))
  "sceNpTusGetData" :ret :i32 :args ((req-id :i32) (target-np-id :addr) (slot-id :i32) (data-status :addr) (data-status-size :u64) (data :addr) (recv-size :u64) (option :addr))
  "sceNpTusGetDataA" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-id :i32) (data-status :addr) (data-status-size :u64) (data :addr) (recv-size :u64) (option :addr))
  "sceNpTusGetDataAAsync" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-id :i32) (data-status :addr) (data-status-size :u64) (data :addr) (recv-size :u64) (option :addr))
  "sceNpTusGetDataAVUser" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-id :i32) (data-status :addr) (data-status-size :u64) (data :addr) (recv-size :u64) (option :addr))
  "sceNpTusGetDataAVUserAsync" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-id :i32) (data-status :addr) (data-status-size :u64) (data :addr) (recv-size :u64) (option :addr))
  "sceNpTusGetDataAsync" :ret :i32 :args ((req-id :i32) (target-np-id :addr) (slot-id :i32) (data-status :addr) (data-status-size :u64) (data :addr) (recv-size :u64) (option :addr))
  "sceNpTusGetDataForCrossSave" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-id :i32) (data-status :addr) (data-status-size :u64) (data :addr) (recv-size :u64) (option :addr))
  "sceNpTusGetDataForCrossSaveAsync" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-id :i32) (data-status :addr) (data-status-size :u64) (data :addr) (recv-size :u64) (option :addr))
  "sceNpTusGetDataForCrossSaveVUser" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-id :i32) (data-status :addr) (data-status-size :u64) (data :addr) (recv-size :u64) (option :addr))
  "sceNpTusGetDataForCrossSaveVUserAsync" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-id :i32) (data-status :addr) (data-status-size :u64) (data :addr) (recv-size :u64) (option :addr))
  "sceNpTusGetDataVUser" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-id :i32) (data-status :addr) (data-status-size :u64) (data :addr) (recv-size :u64) (option :addr))
  "sceNpTusGetDataVUserAsync" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-id :i32) (data-status :addr) (data-status-size :u64) (data :addr) (recv-size :u64) (option :addr))
  "sceNpTusGetFriendsDataStatus" :ret :i32 :args ((req-id :i32) (slot-id :i32) (include-self :i32) (sort-type :i32) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetFriendsDataStatusA" :ret :i32 :args ((req-id :i32) (slot-id :i32) (include-self :i32) (sort-type :i32) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetFriendsDataStatusAAsync" :ret :i32 :args ((req-id :i32) (slot-id :i32) (include-self :i32) (sort-type :i32) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetFriendsDataStatusAsync" :ret :i32 :args ((req-id :i32) (slot-id :i32) (include-self :i32) (sort-type :i32) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetFriendsDataStatusForCrossSave" :ret :i32 :args ((req-id :i32) (slot-id :i32) (include-self :i32) (sort-type :i32) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetFriendsDataStatusForCrossSaveAsync" :ret :i32 :args ((req-id :i32) (slot-id :i32) (include-self :i32) (sort-type :i32) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetFriendsVariable" :ret :i32 :args ((req-id :i32) (slot-id :i32) (include-self :i32) (sort-type :i32) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetFriendsVariableA" :ret :i32 :args ((req-id :i32) (slot-id :i32) (include-self :i32) (sort-type :i32) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetFriendsVariableAAsync" :ret :i32 :args ((req-id :i32) (slot-id :i32) (include-self :i32) (sort-type :i32) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetFriendsVariableAsync" :ret :i32 :args ((req-id :i32) (slot-id :i32) (include-self :i32) (sort-type :i32) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetFriendsVariableForCrossSave" :ret :i32 :args ((req-id :i32) (slot-id :i32) (include-self :i32) (sort-type :i32) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetFriendsVariableForCrossSaveAsync" :ret :i32 :args ((req-id :i32) (slot-id :i32) (include-self :i32) (sort-type :i32) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiSlotDataStatus" :ret :i32 :args ((req-id :i32) (target-np-id :addr) (slot-ids :addr) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiSlotDataStatusA" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-ids :addr) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiSlotDataStatusAAsync" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-ids :addr) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiSlotDataStatusAVUser" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-ids :addr) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiSlotDataStatusAVUserAsync" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-ids :addr) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiSlotDataStatusAsync" :ret :i32 :args ((req-id :i32) (target-np-id :addr) (slot-ids :addr) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiSlotDataStatusForCrossSave" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-ids :addr) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiSlotDataStatusForCrossSaveAsync" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-ids :addr) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiSlotDataStatusForCrossSaveVUser" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-ids :addr) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiSlotDataStatusForCrossSaveVUserAsync" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-ids :addr) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiSlotDataStatusVUser" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-ids :addr) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiSlotDataStatusVUserAsync" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-ids :addr) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiSlotVariable" :ret :i32 :args ((req-id :i32) (target-np-id :addr) (slot-ids :addr) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiSlotVariableA" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-ids :addr) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiSlotVariableAAsync" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-ids :addr) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiSlotVariableAVUser" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-ids :addr) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiSlotVariableAVUserAsync" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-ids :addr) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiSlotVariableAsync" :ret :i32 :args ((req-id :i32) (target-np-id :addr) (slot-ids :addr) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiSlotVariableForCrossSave" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-ids :addr) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiSlotVariableForCrossSaveAsync" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-ids :addr) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiSlotVariableForCrossSaveVUser" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-ids :addr) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiSlotVariableForCrossSaveVUserAsync" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-ids :addr) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiSlotVariableVUser" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-ids :addr) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiSlotVariableVUserAsync" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-ids :addr) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiUserDataStatus" :ret :i32 :args ((req-id :i32) (target-np-id-array :addr) (slot-id :i32) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiUserDataStatusA" :ret :i32 :args ((req-id :i32) (target-account-id-array :addr) (slot-id :i32) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiUserDataStatusAAsync" :ret :i32 :args ((req-id :i32) (target-account-id-array :addr) (slot-id :i32) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiUserDataStatusAVUser" :ret :i32 :args ((req-id :i32) (target-virtual-user-id-array :addr) (slot-id :i32) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiUserDataStatusAVUserAsync" :ret :i32 :args ((req-id :i32) (target-virtual-user-id-array :addr) (slot-id :i32) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiUserDataStatusAsync" :ret :i32 :args ((req-id :i32) (target-np-id-array :addr) (slot-id :i32) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiUserDataStatusForCrossSave" :ret :i32 :args ((req-id :i32) (target-account-id-array :addr) (slot-id :i32) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiUserDataStatusForCrossSaveAsync" :ret :i32 :args ((req-id :i32) (target-account-id-array :addr) (slot-id :i32) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiUserDataStatusForCrossSaveVUser" :ret :i32 :args ((req-id :i32) (target-virtual-user-id-array :addr) (slot-id :i32) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiUserDataStatusForCrossSaveVUserAsync" :ret :i32 :args ((req-id :i32) (target-virtual-user-id-array :addr) (slot-id :i32) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiUserDataStatusVUser" :ret :i32 :args ((req-id :i32) (target-virtual-user-id-array :addr) (slot-id :i32) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiUserDataStatusVUserAsync" :ret :i32 :args ((req-id :i32) (target-virtual-user-id-array :addr) (slot-id :i32) (status-array :addr) (status-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiUserVariable" :ret :i32 :args ((req-id :i32) (target-np-id-array :addr) (slot-id :i32) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiUserVariableA" :ret :i32 :args ((req-id :i32) (target-account-id-array :addr) (slot-id :i32) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiUserVariableAAsync" :ret :i32 :args ((req-id :i32) (target-account-id-array :addr) (slot-id :i32) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiUserVariableAVUser" :ret :i32 :args ((req-id :i32) (target-virtual-user-id-array :addr) (slot-id :i32) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiUserVariableAVUserAsync" :ret :i32 :args ((req-id :i32) (target-virtual-user-id-array :addr) (slot-id :i32) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiUserVariableAsync" :ret :i32 :args ((req-id :i32) (target-np-id-array :addr) (slot-id :i32) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiUserVariableForCrossSave" :ret :i32 :args ((req-id :i32) (target-account-id-array :addr) (slot-id :i32) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiUserVariableForCrossSaveAsync" :ret :i32 :args ((req-id :i32) (target-account-id-array :addr) (slot-id :i32) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiUserVariableForCrossSaveVUser" :ret :i32 :args ((req-id :i32) (target-virtual-user-id-array :addr) (slot-id :i32) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiUserVariableForCrossSaveVUserAsync" :ret :i32 :args ((req-id :i32) (target-virtual-user-id-array :addr) (slot-id :i32) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiUserVariableVUser" :ret :i32 :args ((req-id :i32) (target-virtual-user-id-array :addr) (slot-id :i32) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusGetMultiUserVariableVUserAsync" :ret :i32 :args ((req-id :i32) (target-virtual-user-id-array :addr) (slot-id :i32) (variable-array :addr) (variable-array-size :u64) (array-len :i32) (option :addr))
  "sceNpTusPollAsync" :ret :i32 :args ((req-id :i32) (result :addr))
  "sceNpTusSetData" :ret :i32 :args ((req-id :i32) (target-np-id :addr) (slot-id :i32) (total-size :u64) (send-size :u64) (data :addr) (info :addr) (info-struct-size :u64) (is-last-changed-author :addr) (is-last-changed-date :addr) (option :addr))
  "sceNpTusSetDataA" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-id :i32) (total-size :u64) (send-size :u64) (data :addr) (info :addr) (info-struct-size :u64) (is-last-changed-author :addr) (is-last-changed-date :addr) (option :addr))
  "sceNpTusSetDataAAsync" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-id :i32) (total-size :u64) (send-size :u64) (data :addr) (info :addr) (info-struct-size :u64) (is-last-changed-author :addr) (is-last-changed-date :addr) (option :addr))
  "sceNpTusSetDataAVUser" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-id :i32) (total-size :u64) (send-size :u64) (data :addr) (info :addr) (info-struct-size :u64) (is-last-changed-author :addr) (is-last-changed-date :addr) (option :addr))
  "sceNpTusSetDataAVUserAsync" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-id :i32) (total-size :u64) (send-size :u64) (data :addr) (info :addr) (info-struct-size :u64) (is-last-changed-author :addr) (is-last-changed-date :addr) (option :addr))
  "sceNpTusSetDataAsync" :ret :i32 :args ((req-id :i32) (target-np-id :addr) (slot-id :i32) (total-size :u64) (send-size :u64) (data :addr) (info :addr) (info-struct-size :u64) (is-last-changed-author :addr) (is-last-changed-date :addr) (option :addr))
  "sceNpTusSetDataVUser" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-id :i32) (total-size :u64) (send-size :u64) (data :addr) (info :addr) (info-struct-size :u64) (is-last-changed-author :addr) (is-last-changed-date :addr) (option :addr))
  "sceNpTusSetDataVUserAsync" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-id :i32) (total-size :u64) (send-size :u64) (data :addr) (info :addr) (info-struct-size :u64) (is-last-changed-author :addr) (is-last-changed-date :addr) (option :addr))
  "sceNpTusSetMultiSlotVariable" :ret :i32 :args ((req-id :i32) (target-np-id :addr) (slot-ids :addr) (variable-array :addr) (array-len :i32) (option :addr))
  "sceNpTusSetMultiSlotVariableA" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-ids :addr) (variable-array :addr) (array-len :i32) (option :addr))
  "sceNpTusSetMultiSlotVariableAAsync" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-ids :addr) (variable-array :addr) (array-len :i32) (option :addr))
  "sceNpTusSetMultiSlotVariableAsync" :ret :i32 :args ((req-id :i32) (target-np-id :addr) (slot-ids :addr) (variable-array :addr) (array-len :i32) (option :addr))
  "sceNpTusSetMultiSlotVariableVUser" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-ids :addr) (variable-array :addr) (array-len :i32) (option :addr))
  "sceNpTusSetMultiSlotVariableVUserAsync" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-ids :addr) (variable-array :addr) (array-len :i32) (option :addr))
  "sceNpTusSetThreadParam" :ret :i32 :args ((priority :i32) (affinity :u64))
  "sceNpTusSetTimeout" :ret :i32 :args ((id :i32) (resolve-retry :i32) (resolve-timeout :i32) (conn-timeout :i32) (send-timeout :i32) (recv-timeout :i32))
  "sceNpTusTryAndSetVariable" :ret :i32 :args ((req-id :i32) (target-np-id :addr) (slot-id :i32) (ope-type :i32) (variable :i64) (compare-value :addr) (is-last-changed-author :addr) (is-last-changed-date :addr) (result-variable :addr) (result-variable-size :u64) (option :addr))
  "sceNpTusTryAndSetVariableA" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-id :i32) (ope-type :i32) (variable :i64) (compare-value :addr) (is-last-changed-author :addr) (is-last-changed-date :addr) (result-variable :addr) (result-variable-size :u64) (option :addr))
  "sceNpTusTryAndSetVariableAAsync" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-id :i32) (ope-type :i32) (variable :i64) (compare-value :addr) (is-last-changed-author :addr) (is-last-changed-date :addr) (result-variable :addr) (result-variable-size :u64) (option :addr))
  "sceNpTusTryAndSetVariableAVUser" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-id :i32) (ope-type :i32) (variable :i64) (compare-value :addr) (is-last-changed-author :addr) (is-last-changed-date :addr) (result-variable :addr) (result-variable-size :u64) (option :addr))
  "sceNpTusTryAndSetVariableAVUserAsync" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-id :i32) (ope-type :i32) (variable :i64) (compare-value :addr) (is-last-changed-author :addr) (is-last-changed-date :addr) (result-variable :addr) (result-variable-size :u64) (option :addr))
  "sceNpTusTryAndSetVariableAsync" :ret :i32 :args ((req-id :i32) (target-np-id :addr) (slot-id :i32) (ope-type :i32) (variable :i64) (compare-value :addr) (is-last-changed-author :addr) (is-last-changed-date :addr) (result-variable :addr) (result-variable-size :u64) (option :addr))
  "sceNpTusTryAndSetVariableForCrossSave" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-id :i32) (ope-type :i32) (variable :i64) (compare-value :addr) (is-last-changed-author :addr) (is-last-changed-date :addr) (result-variable :addr) (result-variable-size :u64) (option :addr))
  "sceNpTusTryAndSetVariableForCrossSaveAsync" :ret :i32 :args ((req-id :i32) (target-account-id :u64) (slot-id :i32) (ope-type :i32) (variable :i64) (compare-value :addr) (is-last-changed-author :addr) (is-last-changed-date :addr) (result-variable :addr) (result-variable-size :u64) (option :addr))
  "sceNpTusTryAndSetVariableForCrossSaveVUser" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-id :i32) (ope-type :i32) (variable :i64) (compare-value :addr) (is-last-changed-author :addr) (is-last-changed-date :addr) (result-variable :addr) (result-variable-size :u64) (option :addr))
  "sceNpTusTryAndSetVariableForCrossSaveVUserAsync" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-id :i32) (ope-type :i32) (variable :i64) (compare-value :addr) (is-last-changed-author :addr) (is-last-changed-date :addr) (result-variable :addr) (result-variable-size :u64) (option :addr))
  "sceNpTusTryAndSetVariableVUser" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-id :i32) (ope-type :i32) (variable :i64) (compare-value :addr) (is-last-changed-author :addr) (is-last-changed-date :addr) (result-variable :addr) (result-variable-size :u64) (option :addr))
  "sceNpTusTryAndSetVariableVUserAsync" :ret :i32 :args ((req-id :i32) (target-virtual-user-id :addr) (slot-id :i32) (ope-type :i32) (variable :i64) (compare-value :addr) (is-last-changed-author :addr) (is-last-changed-date :addr) (result-variable :addr) (result-variable-size :u64) (option :addr))
  "sceNpTusWaitAsync" :ret :i32 :args ((req-id :i32) (result :addr)))

(defhle-todo "libSceNpUniversalDataSystem"
  "sceNpUniversalDataSystemIntAbortHandle" :ret :i32 :args ()
  "sceNpUniversalDataSystemIntCheckNetSyncTitles" :ret :i32 :args ()
  "sceNpUniversalDataSystemIntCloseStream" :ret :i32 :args ()
  "sceNpUniversalDataSystemIntCreateContext" :ret :i32 :args ()
  "sceNpUniversalDataSystemIntCreateHandle" :ret :i32 :args ()
  "sceNpUniversalDataSystemIntCreateRecordArray" :ret :i32 :args ((record :addr))
  "sceNpUniversalDataSystemIntCreateRecordData" :ret :i32 :args ((record-type :addr) (record :addr))
  "sceNpUniversalDataSystemIntCreateRecordObject" :ret :i32 :args ((record :addr))
  "sceNpUniversalDataSystemIntDeleteAllData" :ret :i32 :args ()
  "sceNpUniversalDataSystemIntDeleteAllRecord" :ret :i32 :args ()
  "sceNpUniversalDataSystemIntDeleteUserData" :ret :i32 :args ()
  "sceNpUniversalDataSystemIntDeleteUserDataWithServerData" :ret :i32 :args ()
  "sceNpUniversalDataSystemIntDestroyContext" :ret :i32 :args ()
  "sceNpUniversalDataSystemIntDestroyHandle" :ret :i32 :args ()
  "sceNpUniversalDataSystemIntDestroyRecordArray" :ret :i32 :args ((record :addr))
  "sceNpUniversalDataSystemIntDestroyRecordData" :ret :i32 :args ((record :addr))
  "sceNpUniversalDataSystemIntDestroyRecordObject" :ret :i32 :args ((record :addr))
  "sceNpUniversalDataSystemIntGetMemoryStat" :ret :i32 :args ((stat :addr))
  "sceNpUniversalDataSystemIntGetNpCommIdByNpTitleId" :ret :i32 :args ()
  "sceNpUniversalDataSystemIntGetNpTitleIdListByNpCommId" :ret :i32 :args ()
  "sceNpUniversalDataSystemIntGetObjectState" :ret :i32 :args ()
  "sceNpUniversalDataSystemIntInitialize" :ret :i32 :args ((param :addr))
  "sceNpUniversalDataSystemIntNetSyncTitles" :ret :i32 :args ()
  "sceNpUniversalDataSystemIntOpenObjectsDefinitionConfStream" :ret :i32 :args ()
  "sceNpUniversalDataSystemIntOpenObjectsDefinitionConfStreamByObjectId" :ret :i32 :args ()
  "sceNpUniversalDataSystemIntOpenStreamByUri" :ret :i32 :args ()
  "sceNpUniversalDataSystemIntPostRecordData" :ret :i32 :args ()
  "sceNpUniversalDataSystemIntReadStream" :ret :i32 :args ()
  "sceNpUniversalDataSystemIntRecordArraySetArray" :ret :i32 :args ((record :addr) (value :addr) (value-ptr :addr))
  "sceNpUniversalDataSystemIntRecordArraySetBinary" :ret :i32 :args ((record :addr) (value :addr) (size :usize))
  "sceNpUniversalDataSystemIntRecordArraySetBool" :ret :i32 :args ((record :addr) (value :bool))
  "sceNpUniversalDataSystemIntRecordArraySetFloat32" :ret :i32 :args ((record :addr) (value :f32))
  "sceNpUniversalDataSystemIntRecordArraySetFloat64" :ret :i32 :args ((record :addr) (value :f64))
  "sceNpUniversalDataSystemIntRecordArraySetInt32" :ret :i32 :args ((record :addr) (value :i32))
  "sceNpUniversalDataSystemIntRecordArraySetInt64" :ret :i32 :args ((record :addr) (value :i64))
  "sceNpUniversalDataSystemIntRecordArraySetObject" :ret :i32 :args ((record :addr) (value :addr) (value-ptr :addr))
  "sceNpUniversalDataSystemIntRecordArraySetString" :ret :i32 :args ((record :addr) (value :addr))
  "sceNpUniversalDataSystemIntRecordArraySetUInt32" :ret :i32 :args ((record :addr) (value :u32))
  "sceNpUniversalDataSystemIntRecordArraySetUInt64" :ret :i32 :args ((record :addr) (value :u64))
  "sceNpUniversalDataSystemIntRecordDataEstimateSize" :ret :i32 :args ((record :addr) (size :addr))
  "sceNpUniversalDataSystemIntRecordObjectSetArray" :ret :i32 :args ((record :addr) (key :addr) (value :addr) (value-ptr :addr))
  "sceNpUniversalDataSystemIntRecordObjectSetBinary" :ret :i32 :args ((record :addr) (key :addr) (value :addr) (size :usize))
  "sceNpUniversalDataSystemIntRecordObjectSetBool" :ret :i32 :args ((record :addr) (key :addr) (value :bool))
  "sceNpUniversalDataSystemIntRecordObjectSetFloat32" :ret :i32 :args ((record :addr) (key :addr) (value :f32))
  "sceNpUniversalDataSystemIntRecordObjectSetFloat64" :ret :i32 :args ((record :addr) (key :addr) (value :f64))
  "sceNpUniversalDataSystemIntRecordObjectSetInt32" :ret :i32 :args ((record :addr) (key :addr) (value :i32))
  "sceNpUniversalDataSystemIntRecordObjectSetInt64" :ret :i32 :args ((record :addr) (key :addr) (value :i64))
  "sceNpUniversalDataSystemIntRecordObjectSetObject" :ret :i32 :args ((record :addr) (key :addr) (value :addr) (value-ptr :addr))
  "sceNpUniversalDataSystemIntRecordObjectSetString" :ret :i32 :args ((record :addr) (key :addr) (value :addr))
  "sceNpUniversalDataSystemIntRecordObjectSetUInt32" :ret :i32 :args ((record :addr) (key :addr) (value :u32))
  "sceNpUniversalDataSystemIntRecordObjectSetUInt64" :ret :i32 :args ((record :addr) (key :addr) (value :u64))
  "sceNpUniversalDataSystemIntTerminate" :ret :i32 :args ())

(defhle-todo "libSceNpUtility"
  "#3BZG8C8D62Q" :ret :i32 :args ()
  "#VVM+zY9FiEU" :ret :i32 :args ()
  "sceNpAdvppBandwidthDownloadBegin" :ret :i32 :args ()
  "sceNpAdvppBandwidthDownloadEnd" :ret :i32 :args ()
  "sceNpAppInfoIntAbortRequest" :ret :i32 :args ()
  "sceNpAppInfoIntCheckAvailability" :ret :i32 :args ((argument1 :u32) (argument2 :addr) (argument3 :u32) (argument4 :addr) (argument5 :addr))
  "sceNpAppInfoIntCheckAvailabilityA" :ret :i32 :args ((argument1 :u32) (argument2 :u32) (argument3 :u32) (argument4 :addr) (argument5 :addr))
  "sceNpAppInfoIntCheckAvailabilityAll" :ret :i32 :args ((argument1 :u32) (argument2 :addr) (argument3 :u32) (argument4 :addr) (argument5 :u64) (argument6 :addr))
  "sceNpAppInfoIntCheckAvailabilityAllA" :ret :i32 :args ((argument1 :u32) (argument2 :u32) (argument3 :u32) (argument4 :addr) (argument5 :u64) (argument6 :addr))
  "sceNpAppInfoIntCheckServiceAvailability" :ret :i32 :args ((argument1 :u32) (argument2 :addr) (argument3 :u32) (argument4 :u32) (argument5 :addr) (argument6 :addr))
  "sceNpAppInfoIntCheckServiceAvailabilityA" :ret :i32 :args ((argument1 :u32) (argument2 :u32) (argument3 :u32) (argument4 :u32) (argument5 :addr) (argument6 :addr))
  "sceNpAppInfoIntCheckServiceAvailabilityAll" :ret :i32 :args ((argument1 :u32) (argument2 :addr) (argument3 :u32) (argument4 :u32) (argument5 :addr) (argument6 :u64) (argument7 :addr))
  "sceNpAppInfoIntCheckServiceAvailabilityAllA" :ret :i32 :args ((argument1 :u32) (argument2 :u32) (argument3 :u32) (argument4 :u32) (argument5 :addr) (argument6 :u64) (argument7 :addr))
  "sceNpAppInfoIntCreateRequest" :ret :i32 :args ((request-id :addr))
  "sceNpAppInfoIntDestroyRequest" :ret :i32 :args ()
  "sceNpAppInfoIntFinalize" :ret :void :args ()
  "sceNpAppInfoIntInitialize" :ret :i32 :args ((user-id :i32))
  "sceNpAppLaunchLink2IntAbortRequest" :ret :i32 :args ((request-id :i32))
  "sceNpAppLaunchLink2IntCreateRequest" :ret :i32 :args ((user-id :i32) (param :addr) (request-id :addr))
  "sceNpAppLaunchLink2IntDestroyRequest" :ret :i32 :args ((request-id :i32))
  "sceNpAppLaunchLink2IntFinalize" :ret :void :args ()
  "sceNpAppLaunchLink2IntGetCompatibleTitleIdList" :ret :i32 :args ((request-id :i32) (title-id-list :addr) (title-id-num :addr))
  "sceNpAppLaunchLink2IntGetCompatibleTitleIdNum" :ret :i32 :args ((request-id :i32) (title-id-num :addr))
  "sceNpAppLaunchLink2IntInitialize" :ret :i32 :args ((user-id :i32))
  "sceNpAppLaunchLinkIntAbortRequest" :ret :i32 :args ((request-id :i32))
  "sceNpAppLaunchLinkIntCreateRequest" :ret :i32 :args ((user-id :i32) (param :addr) (request-id :addr))
  "sceNpAppLaunchLinkIntDestroyRequest" :ret :i32 :args ((request-id :i32))
  "sceNpAppLaunchLinkIntFinalize" :ret :void :args ()
  "sceNpAppLaunchLinkIntGetCompatibleTitleIdList" :ret :i32 :args ((request-id :i32) (title-id-list :addr) (title-id-num :addr))
  "sceNpAppLaunchLinkIntGetCompatibleTitleIdNum" :ret :i32 :args ((request-id :i32) (title-id-num :addr))
  "sceNpAppLaunchLinkIntInitialize" :ret :i32 :args ((user-id :i32))
  "sceNpBandwidthTestAbort" :ret :i32 :args ((context-id :i32))
  "sceNpBandwidthTestInitStart" :ret :i32 :args ()
  "sceNpBandwidthTestInitStartDownloadInternal" :ret :i32 :args ()
  "sceNpBandwidthTestInitStartUploadInternal" :ret :i32 :args ()
  "sceNpBandwidthTestShutdownWithDetailedInfo" :ret :i32 :args ()
  "sceNpLookupAbortRequest" :ret :i32 :args ((req-id :i32))
  "sceNpLookupCreateAsyncRequest" :ret :i32 :args ((title-ctx-id :i32) (param :addr))
  "sceNpLookupCreateRequest" :ret :i32 :args ((title-ctx-id :i32))
  "sceNpLookupCreateTitleCtx" :ret :i32 :args ((self-np-id :addr))
  "sceNpLookupCreateTitleCtxA" :ret :i32 :args ((user-id :i32))
  "sceNpLookupDeleteRequest" :ret :i32 :args ((req-id :i32))
  "sceNpLookupDeleteTitleCtx" :ret :i32 :args ((title-ctx-id :i32))
  "sceNpLookupNetAbortRequest" :ret :i32 :args ((request-id :i32))
  "sceNpLookupNetCensorComment" :ret :i32 :args ((request-id :i32) (np-id :addr) (comment :addr) (option :addr))
  "sceNpLookupNetConvertJidToNpId" :ret :i32 :args ()
  "sceNpLookupNetConvertNpIdToJid" :ret :i32 :args ()
  "sceNpLookupNetCreateRequest" :ret :i32 :args ((title-ctx-id :i32))
  "sceNpLookupNetCreateTitleCtx" :ret :i32 :args ((self-np-id :addr) (np-id :addr))
  "sceNpLookupNetDeleteRequest" :ret :i32 :args ((request-id :i32))
  "sceNpLookupNetDeleteTitleCtx" :ret :i32 :args ((title-ctx-id :i32))
  "sceNpLookupNetInit" :ret :i32 :args ()
  "sceNpLookupNetInitWithFunctionPointer" :ret :i32 :args ((param :addr) (function-pointer :addr))
  "sceNpLookupNetInitWithMemoryPool" :ret :i32 :args ((param :addr) (pool :addr))
  "sceNpLookupNetIsInit" :ret :i32 :args ((out :addr))
  "sceNpLookupNetNpId" :ret :i32 :args ((request-id :i32) (online-id :addr) (np-id :addr) (option :addr))
  "sceNpLookupNetSanitizeComment" :ret :i32 :args ((request-id :i32) (np-id :addr) (comment :addr) (sanitized-comment :addr) (option :addr))
  "sceNpLookupNetSetTimeout" :ret :i32 :args ((id :i32) (resolve-retry :i32) (resolve-timeout :i32) (connect-timeout :i32) (send-timeout :i32) (receive-timeout :i32))
  "sceNpLookupNetTerm" :ret :i32 :args ()
  "sceNpLookupNpId" :ret :i32 :args ((req-id :i32) (online-id :addr) (np-id :addr) (option :addr))
  "sceNpLookupPollAsync" :ret :i32 :args ((req-id :i32) (result :addr))
  "sceNpLookupSetTimeout" :ret :i32 :args ((id :i32) (resolve-retry :i32) (resolve-timeout :u32) (conn-timeout :u32) (send-timeout :u32) (recv-timeout :u32))
  "sceNpLookupWaitAsync" :ret :i32 :args ((req-id :i32) (result :addr))
  "sceNpServiceChecker2IntAbortRequest" :ret :i32 :args ((request-id :i32))
  "sceNpServiceChecker2IntCreateRequest" :ret :i32 :args ((request-id :addr))
  "sceNpServiceChecker2IntDestroyRequest" :ret :i32 :args ((request-id :i32))
  "sceNpServiceChecker2IntFinalize" :ret :i32 :args ()
  "sceNpServiceChecker2IntGetServiceAvailability" :ret :i32 :args ((request-id :i32) (np-id :addr) (result :addr))
  "sceNpServiceChecker2IntGetServiceAvailabilityA" :ret :i32 :args ((request-id :i32) (user-id :i32) (result :addr))
  "sceNpServiceChecker2IntInitialize" :ret :i32 :args ()
  "sceNpServiceChecker2IntIsSetServiceType" :ret :i32 :args ((service-types :addr) (service-type :u32))
  "sceNpServiceCheckerIntAbortRequest" :ret :i32 :args ((request-id :i32))
  "sceNpServiceCheckerIntCreateRequest" :ret :i32 :args ((np-id :addr) (request-id :addr))
  "sceNpServiceCheckerIntDestroyRequest" :ret :i32 :args ((request-id :i32))
  "sceNpServiceCheckerIntFinalize" :ret :void :args ()
  "sceNpServiceCheckerIntGetAvailability" :ret :i32 :args ((request-id :i32) (np-id :addr) (result :addr))
  "sceNpServiceCheckerIntGetAvailabilityList" :ret :i32 :args ((request-id :i32) (np-ids :addr) (count :usize) (results :addr))
  "sceNpServiceCheckerIntInitialize" :ret :i32 :args ((user-id :i32))
  "sceNpServiceCheckerIntIsCached" :ret :i32 :args ((request-id :i32) (cached :addr))
  "sceNpTitleMetadataIntAbortRequest" :ret :i32 :args ((request-id :i32))
  "sceNpTitleMetadataIntCreateRequest" :ret :i32 :args ()
  "sceNpTitleMetadataIntDeleteRequest" :ret :i32 :args ((request-id :i32))
  "sceNpTitleMetadataIntGetInfo" :ret :i32 :args ((argument1 :u32) (argument2 :addr) (argument3 :addr))
  "sceNpTitleMetadataIntGetNpTitleId" :ret :i32 :args ((title-id :addr) (title-id-length :usize) (np-title-id :addr))
  "sceNpUtilityInit" :ret :i32 :args ()
  "sceNpUtilityTerm" :ret :i32 :args ()
  "sceNpWordFilterAbortRequest" :ret :i32 :args ((req-id :i32))
  "sceNpWordFilterCensorComment" :ret :i32 :args ((req-id :i32) (comment :addr) (option :addr))
  "sceNpWordFilterCreateAsyncRequest" :ret :i32 :args ((title-ctx-id :i32) (param :addr))
  "sceNpWordFilterCreateRequest" :ret :i32 :args ((title-ctx-id :i32))
  "sceNpWordFilterCreateTitleCtx" :ret :i32 :args ((self-np-id :addr))
  "sceNpWordFilterCreateTitleCtxA" :ret :i32 :args ((user-id :i32))
  "sceNpWordFilterDeleteRequest" :ret :i32 :args ((req-id :i32))
  "sceNpWordFilterDeleteTitleCtx" :ret :i32 :args ((title-ctx-id :i32))
  "sceNpWordFilterPollAsync" :ret :i32 :args ((req-id :i32) (result :addr))
  "sceNpWordFilterSanitizeComment" :ret :i32 :args ((req-id :i32) (comment :addr) (sanitized-comment :addr) (option :addr))
  "sceNpWordFilterSetTimeout" :ret :i32 :args ((id :i32) (resolve-retry :i32) (resolve-timeout :u32) (conn-timeout :u32) (send-timeout :u32) (recv-timeout :u32))
  "sceNpWordFilterWaitAsync" :ret :i32 :args ((req-id :i32) (result :addr)))

(defhle-todo "libSceNpWebApi"
  "#+aMuhoVidDY" "#0cCtt7Uv6rU" "#4yR2XRjuTRI" "#54n5gNkHtlM" "#B4OVXU6VY9o" "#BkxO0e2+ueg" "#Gm138-2DI6g"
  "#HgaTom-g+VQ" "#JKm18ddwAM8" "#JNiFPWtH-Hk" "#KEYeKen41pc" "#PCliRwT6ueA" "#PwJ4BO0uwR4" "#QGbJTngpl80"
  "#U2KAvj2rtSE" "#V6DhvHJCGfM" "#WBl0nAQLZjc" "#YZjQyCXoYxk" "#YfK56KsJN0M" "#a8OI5hE-DUQ" "#daA4FMfpA58"
  "#eJ1gJsUhQW4" "#fe1j0GOZ7-8" "#flWi3MA9OVo" "#fwS31KfUHoA" "#jhZyUt+lyVc" "#ldAEblBOOwk" "#lyhL-aTxj98"
  "#meMsH0c36rQ" "#nP9mHqC8v4M" "#nrDh9GesOyk"
  "#ojGP5vur+qM" :ret :bool :args ((object :addr))
  "#ugei4b97OXE" "#vQgD7uDMKaA" "#vm9OVSS7E18" "#wNSQ60gepNA" "#wXXTksptCEo"
  "#zQE2rxZdLy8" :ret :bool :args ((object :addr))
  "sceNpWebApiAbortHandle" :ret :i32 :args ((lib-ctx-id :i32) (handle-id :i32))
  "sceNpWebApiAbortRequest" :ret :i32 :args ((request-id :i64))
  "sceNpWebApiAddHttpRequestHeader" :ret :i32 :args ((request-id :i64) (field-name :addr) (value :addr))
  "sceNpWebApiAddMultipartPart" :ret :i32 :args ((request-id :i64) (parameter :addr) (part-index :addr))
  "sceNpWebApiCheckTimeout" :ret :void :args ()
  "sceNpWebApiClearAllUnusedConnection" :ret :i32 :args ((title-user-ctx-id :i32) (keep :bool))
  "sceNpWebApiClearUnusedConnection" :ret :i32 :args ((title-user-ctx-id :i32) (target :addr) (keep :bool))
  "sceNpWebApiCreateContext" :ret :i32 :args ((lib-ctx-id :i32) (online-id :addr))
  "sceNpWebApiCreateContextA" :ret :i32 :args ((lib-ctx-id :i32) (user-id :i32))
  "sceNpWebApiCreateExtdPushEventFilter" :ret :i32 :args ((lib-ctx-id :i32) (handle-id :i32) (np-service-name :addr) (np-service-label :u32) (filter-param :addr) (filter-param-num :usize))
  "sceNpWebApiCreateHandle" :ret :i32 :args ((lib-ctx-id :i32))
  "sceNpWebApiCreateMultipartRequest" :ret :i32 :args ((title-user-ctx-id :i32) (api-group :addr) (path :addr) (method :i32) (request-id :addr))
  "sceNpWebApiCreatePushEventFilter" :ret :i32 :args ((lib-ctx-id :i32) (filter-param :addr) (filter-param-num :usize))
  "sceNpWebApiCreateRequest" :ret :i32 :args ((title-user-ctx-id :i32) (api-group :addr) (path :addr) (method :i32) (content-parameter :addr) (request-id :addr))
  "sceNpWebApiCreateServicePushEventFilter" :ret :i32 :args ((lib-ctx-id :i32) (handle-id :i32) (np-service-name :addr) (np-service-label :u32) (filter-param :addr) (filter-param-num :usize))
  "sceNpWebApiDeleteContext" :ret :i32 :args ((title-user-ctx-id :i32))
  "sceNpWebApiDeleteExtdPushEventFilter" :ret :i32 :args ((lib-ctx-id :i32) (filter-id :i32))
  "sceNpWebApiDeleteHandle" :ret :i32 :args ((lib-ctx-id :i32) (handle-id :i32))
  "sceNpWebApiDeletePushEventFilter" :ret :i32 :args ((lib-ctx-id :i32) (filter-id :i32))
  "sceNpWebApiDeleteRequest" :ret :i32 :args ((request-id :i64))
  "sceNpWebApiDeleteServicePushEventFilter" :ret :i32 :args ((lib-ctx-id :i32) (filter-id :i32))
  "sceNpWebApiGetConnectionStats" :ret :i32 :args ((title-user-ctx-id :i32) (target :addr) (result :addr))
  "sceNpWebApiGetErrorCode" :ret :i32 :args ((http-status :i32) (json :addr) (length :usize))
  "sceNpWebApiGetHttpResponseHeaderValue" :ret :i32 :args ((request-id :i64) (field-name :addr) (value :addr) (value-size :usize))
  "sceNpWebApiGetHttpResponseHeaderValueLength" :ret :i32 :args ((request-id :i64) (field-name :addr) (value-length :addr))
  "sceNpWebApiGetHttpStatusCode" :ret :i32 :args ((request-id :i64) (status-code :addr))
  "sceNpWebApiGetMemoryPoolStats" :ret :i32 :args ((lib-ctx-id :i32) (stats :addr))
  "sceNpWebApiInitialize" :ret :i32 :args ((lib-http-ctx-id :i32) (pool-size :usize))
  "sceNpWebApiInitializeForPresence" :ret :i32 :args ((lib-http-ctx-id :i32) (pool-size :usize))
  "sceNpWebApiIntCreateCtxIndExtdPushEventFilter" :ret :i32 :args ((lib-ctx-id :i32) (handle-id :i32) (filter-param :addr) (filter-param-num :usize))
  "sceNpWebApiIntCreateRequest" :ret :i32 :args ((title-user-ctx-id :i32) (api-group :addr) (path :addr) (method :i32) (content-parameter :addr) (internal-args :addr) (request-id :addr))
  "sceNpWebApiIntCreateServicePushEventFilter" :ret :i32 :args ((lib-ctx-id :i32) (handle-id :i32) (np-service-name :addr) (np-service-label :u32) (filter-param :addr) (filter-param-num :usize))
  "sceNpWebApiIntInitialize" :ret :i32 :args ((args :addr))
  "sceNpWebApiIntRegisterServicePushEventCallback" :ret :i32 :args ((title-user-ctx-id :i32) (filter-id :i32) (callback :addr) (user-arg :addr))
  "sceNpWebApiIntRegisterServicePushEventCallbackA" :ret :i32 :args ((title-user-ctx-id :i32) (filter-id :i32) (callback :addr) (user-arg :addr))
  "sceNpWebApiReadData" :ret :i32 :args ((request-id :i64) (data :addr) (size :usize))
  "sceNpWebApiRegisterExtdPushEventCallback" :ret :i32 :args ((title-user-ctx-id :i32) (filter-id :i32) (callback :addr) (user-arg :addr))
  "sceNpWebApiRegisterExtdPushEventCallbackA" :ret :i32 :args ((title-user-ctx-id :i32) (filter-id :i32) (callback :addr) (user-arg :addr))
  "sceNpWebApiRegisterNotificationCallback" :ret :i32 :args ((title-user-ctx-id :i32) (callback :addr) (user-arg :addr))
  "sceNpWebApiRegisterPushEventCallback" :ret :i32 :args ((title-user-ctx-id :i32) (filter-id :i32) (callback :addr) (user-arg :addr))
  "sceNpWebApiRegisterServicePushEventCallback" :ret :i32 :args ((title-user-ctx-id :i32) (filter-id :i32) (callback :addr) (user-arg :addr))
  "sceNpWebApiSendMultipartRequest" :ret :i32 :args ((request-id :i64) (part-index :i32) (data :addr) (data-size :usize))
  "sceNpWebApiSendMultipartRequest2" :ret :i32 :args ((request-id :i64) (part-index :i32) (data :addr) (data-size :usize) (response-information :addr))
  "sceNpWebApiSendRequest" :ret :i32 :args ((request-id :i64) (data :addr) (data-size :usize))
  "sceNpWebApiSendRequest2" :ret :i32 :args ((request-id :i64) (data :addr) (data-size :usize) (response-information :addr))
  "sceNpWebApiSetHandleTimeout" :ret :i32 :args ((lib-ctx-id :i32) (handle-id :i32) (timeout :u32))
  "sceNpWebApiSetMaxConnection" :ret :i32 :args ((lib-ctx-id :i32) (max-connection :i32))
  "sceNpWebApiSetMultipartContentType" :ret :i32 :args ((request-id :i64) (type-name :addr) (boundary :addr))
  "sceNpWebApiSetRequestTimeout" :ret :i32 :args ((request-id :i64) (timeout :u32))
  "sceNpWebApiTerminate" :ret :i32 :args ((lib-ctx-id :i32))
  "sceNpWebApiUnregisterExtdPushEventCallback" :ret :i32 :args ((title-user-ctx-id :i32) (callback-id :i32))
  "sceNpWebApiUnregisterNotificationCallback" :ret :i32 :args ((title-user-ctx-id :i32))
  "sceNpWebApiUnregisterPushEventCallback" :ret :i32 :args ((title-user-ctx-id :i32) (callback-id :i32))
  "sceNpWebApiUnregisterServicePushEventCallback" :ret :i32 :args ((title-user-ctx-id :i32) (callback-id :i32))
  "sceNpWebApiUtilityParseNpId" :ret :i32 :args ((json-np-id :addr) (np-id :addr))
  "sceNpWebApiVshInitialize" :ret :i32 :args ((lib-http-ctx-id :i32) (pool-size :usize)))

(defhle-todo "libSceNpWebApi2"
  "#4N85o28Ifbk" :ret :i32 :args ()
  "#A9IoYzANK3M" :ret :i32 :args ()
  "#lylvdXiq1UE" :ret :i32 :args ()
  "#qaMcX2+6ZiA" :ret :i32 :args ()
  "sceNpWebApi2AddMultipartPart" :ret :i32 :args ((request-id :i64) (part-parameter :addr) (part-index :addr))
  "sceNpWebApi2AddWebTraceTag" :ret :i32 :args ((request-id :i64) (value :addr))
  "sceNpWebApi2CreateMultipartRequest" :ret :i32 :args ((user-ctx-id :i32) (api-group :addr) (path :addr) (method :addr) (request-id :addr))
  "sceNpWebApi2InitializeForPresence" :ret :i32 :args ((lib-http-ctx-id :i32) (pool-size :u64))
  "sceNpWebApi2IntCreateRequest" :ret :i32 :args ()
  "sceNpWebApi2IntGlobalPush2Initialize" :ret :i32 :args ()
  "sceNpWebApi2IntGlobalPush2Terminate" :ret :i32 :args ()
  "sceNpWebApi2IntInitialize" :ret :i32 :args ((args :addr))
  "sceNpWebApi2IntInitialize2" :ret :i32 :args ((args :addr))
  "sceNpWebApi2IntPushEventCreateCtxIndFilter" :ret :i32 :args ()
  "sceNpWebApi2IntPushEventCreateDestPs4CtxIndFilter" :ret :i32 :args ()
  "sceNpWebApi2PushEventAbortHandle" :ret :i32 :args ((library-context-id :i32) (handle-id :i32))
  "sceNpWebApi2PushEventSetHandleTimeout" :ret :i32 :args ((library-context-id :i32) (handle-id :i32) (timeout :u32))
  "sceNpWebApi2SendMultipartRequest" :ret :i32 :args ((request-id :i64) (part-index :i32) (data :addr) (data-size :u64) (resp-info-option :addr))
  "sceNpWebApi2SetMultipartContentType" :ret :i32 :args ((request-id :i64) (type-name :addr) (boundary :addr))
  "sceNpWebApi2SetRequestTimeout" :ret :i32 :args ((request-id :i64) (timeout :u32)))

(defhle-todo "libSceOpusCeltDec"
  "sceOpusCeltDecCreate" :ret :i32 :args ((state :addr) (sample-rate :i32) (channels :i32))
  "sceOpusCeltDecCreateEx" :ret :i32 :args ((context :addr) (state :addr) (sample-rate :i32) (channels :i32))
  "sceOpusCeltDecCtl" :ret :i32 :args ((state :addr) (request :i32)) :variadic 1
  "sceOpusCeltDecDecode" :ret :i32 :args ((state :addr) (data :addr) (bytes :i32) (pcm :addr) (capacity :i32))
  "sceOpusCeltDecDecodeFloat" :ret :i32 :args ((state :addr) (data :addr) (bytes :i32) (pcm :addr) (capacity :i32))
  "sceOpusCeltDecDecodeFloatWithPriority" :ret :i32 :args ((state :addr) (data :addr) (bytes :i32) (pcm :addr) (capacity :i32) (priority :i32))
  "sceOpusCeltDecDecodeWithPriority" :ret :i32 :args ((state :addr) (data :addr) (bytes :i32) (pcm :addr) (capacity :i32) (priority :i32))
  "sceOpusCeltDecDestroy" :ret :i32 :args ((state :addr))
  "sceOpusCeltDecGetSize" :ret :i32 :args ((channels :i32))
  "sceOpusCeltDecInitialize" :ret :i32 :args ((context :addr))
  "sceOpusCeltDecTerminate" :ret :i32 :args ((context :addr)))

(defhle-todo "libSceOpusCeltEnc"
  "sceOpusCeltEncCreate" :ret :i32 :args ((encoder :addr) (sample-rate :i32) (channels :i32) (application :i32))
  "sceOpusCeltEncCreateEx" :ret :i32 :args ((context-id :addr) (encoder :addr) (sample-rate :i32) (channels :i32) (application :i32))
  "sceOpusCeltEncCtl" :ret :i32 :args ((encoder :addr) (request :i32)) :variadic 1
  "sceOpusCeltEncDestroy" :ret :i32 :args ((encoder :addr))
  "sceOpusCeltEncEncode" :ret :i32 :args ((encoder :addr) (samples :addr) (frame-size :i32) (data :addr) (max-data-bytes :i32))
  "sceOpusCeltEncEncodeFloat" :ret :i32 :args ((encoder :addr) (samples :addr) (frame-size :i32) (data :addr) (max-data-bytes :i32))
  "sceOpusCeltEncEncodeFloatWithPriority" :ret :i32 :args ((encoder :addr) (samples :addr) (frame-size :i32) (data :addr) (max-data-bytes :i32) (priority :u32))
  "sceOpusCeltEncEncodeWithPriority" :ret :i32 :args ((encoder :addr) (samples :addr) (frame-size :i32) (data :addr) (max-data-bytes :i32) (priority :u32))
  "sceOpusCeltEncGetAjmContext" :ret :i32 :args ((encoder :addr) (context-id :addr))
  "sceOpusCeltEncGetSize" :ret :i32 :args ((channels :i32))
  "sceOpusCeltEncInitialize" :ret :i32 :args ((context-id :addr))
  "sceOpusCeltEncTerminate" :ret :i32 :args ((context-id :addr))
  "sceOpusCeltMultistreamEncCreate" :ret :i32 :args ((encoder :addr) (sample-rate :i32) (streams :i32) (coupled-streams :i32) (mapping :addr) (application :i32))
  "sceOpusCeltMultistreamEncCreateEx" :ret :i32 :args ((context-id :addr) (encoder :addr) (sample-rate :i32) (streams :i32) (coupled-streams :i32) (mapping :addr) (application :i32))
  "sceOpusCeltMultistreamEncCtl" :ret :i32 :args ((encoder :addr) (request :i32)) :variadic 1)

(defhle-todo "libSceOpusDec"
  "sceOpusDecCancel" :ret :i32 :args ((argument1 :addr))
  "sceOpusDecCreate" :ret :i32 :args ((argument1 :addr) (argument2 :i32) (argument3 :i32))
  "sceOpusDecCreateEx" :ret :i32 :args ((context :addr) (state :addr) (sample-rate :i32) (channels :i32))
  "sceOpusDecCtl" :ret :i32 :args ((state :addr) (request :i32)) :variadic 1
  "sceOpusDecDecode" :ret :i32 :args ((state :addr) (data :addr) (bytes :i32) (pcm :addr) (capacity :i32))
  "sceOpusDecDecodeFloat" :ret :i32 :args ((state :addr) (data :addr) (bytes :i32) (pcm :addr) (capacity :i32))
  "sceOpusDecDecodeFloatWithPriority" :ret :i32 :args ((state :addr) (data :addr) (bytes :i32) (pcm :addr) (capacity :i32) (priority :i32))
  "sceOpusDecDecodeFloatWithPriorityAndTimeout" :ret :i32 :args ((state :addr) (data :addr) (bytes :i32) (pcm :addr) (capacity :i32) (priority :i32) (timeout :u32) (result :addr))
  "sceOpusDecDecodeWithPriority" :ret :i32 :args ((state :addr) (data :addr) (bytes :i32) (pcm :addr) (capacity :i32) (priority :i32))
  "sceOpusDecDecodeWithPriorityAndTimeout" :ret :i32 :args ((state :addr) (data :addr) (bytes :i32) (pcm :addr) (capacity :i32) (priority :i32) (timeout :u32) (result :addr))
  "sceOpusDecDestroy" :ret :i32 :args ((state :addr))
  "sceOpusDecGetAjmContext" :ret :i32 :args ((state :addr) (ajm-context :addr))
  "sceOpusDecGetSize" :ret :i32 :args ((channels :i32))
  "sceOpusDecInitialize" :ret :i32 :args ((context :addr))
  "sceOpusDecTerminate" :ret :i32 :args ((context :addr))
  "sceOpusMultistreamDecCancel" :ret :i32 :args ((state :addr))
  "sceOpusMultistreamDecCreate" :ret :i32 :args ((state :addr) (sample-rate :i32) (channels :u32) (argument4 :u32) (streams :u32) (coupled-streams :u32))
  "sceOpusMultistreamDecCreateEx" :ret :i32 :args ((context :addr) (state :addr) (sample-rate :i32) (channels :u32) (argument5 :u32) (streams :u32) (coupled-streams :u32))
  "sceOpusMultistreamDecCtl" :ret :i32 :args ((state :addr))
  "sceOpusMultistreamDecDecode" :ret :i32 :args ((state :addr) (data :addr) (bytes :u32) (pcm :addr) (capacity :i32))
  "sceOpusMultistreamDecDecodeFloat" :ret :i32 :args ((state :addr) (data :addr) (bytes :u32) (pcm :addr) (capacity :i32))
  "sceOpusMultistreamDecDecodeFloatWithPriority" :ret :i32 :args ((state :addr) (data :addr) (bytes :u32) (pcm :addr) (capacity :i32) (priority :i32))
  "sceOpusMultistreamDecDecodeFloatWithPriorityAndTimeout" :ret :i32 :args ((state :addr) (data :addr) (bytes :u32) (pcm :addr) (capacity :i32) (priority :i32))
  "sceOpusMultistreamDecDecodeWithPriority" :ret :i32 :args ((state :addr) (data :addr) (bytes :u32) (pcm :addr) (capacity :i32) (priority :i32))
  "sceOpusMultistreamDecDecodeWithPriorityAndTimeout" :ret :i32 :args ((state :addr) (data :addr) (bytes :u32) (pcm :addr) (capacity :i32) (priority :i32))
  "sceOpusMultistreamDecDestroy" :ret :i32 :args ((state :addr))
  "sceOpusMultistreamDecGetAjmContext" :ret :i32 :args ((state :addr) (ajm-context :addr))
  "sceOpusMultistreamDecGetSize" :ret :i32 :args ((channels :i32) (streams :i32) (coupled-streams :i32))
  "sceOpusMultistreamDecInitialize" :ret :i32 :args ((context :addr))
  "sceOpusMultistreamDecTerminate" :ret :i32 :args ((context :addr)))

(defhle-todo "libSceOpusSilkEnc"
  "sceOpusSilkEncCancel" :ret :i32 :args ((encoder :addr) (batch-id :u32))
  "sceOpusSilkEncCreate" :ret :i32 :args ((encoder :addr) (sample-rate :i32) (channels :i32) (application :i32))
  "sceOpusSilkEncCreateEx" :ret :i32 :args ((context-id :addr) (encoder :addr) (sample-rate :i32) (channels :i32) (application :i32))
  "sceOpusSilkEncCtl" :ret :i32 :args ((encoder :addr) (request :i32)) :variadic 1
  "sceOpusSilkEncDestroy" :ret :i32 :args ((encoder :addr))
  "sceOpusSilkEncEncode" :ret :i32 :args ((encoder :addr) (samples :addr) (frame-size :i32) (data :addr) (max-data-bytes :i32))
  "sceOpusSilkEncEncodeFloat" :ret :i32 :args ((encoder :addr) (samples :addr) (frame-size :i32) (data :addr) (max-data-bytes :i32))
  "sceOpusSilkEncEncodeFloatWithPriority" :ret :i32 :args ((encoder :addr) (samples :addr) (frame-size :i32) (data :addr) (max-data-bytes :i32) (priority :u32))
  "sceOpusSilkEncEncodeFloatWithPriorityAndTimeout" :ret :i32 :args ((encoder :addr) (samples :addr) (frame-size :i32) (data :addr) (max-data-bytes :i32) (priority :u32) (timeout :u32) (batch-id :addr))
  "sceOpusSilkEncEncodeWithPriority" :ret :i32 :args ((encoder :addr) (samples :addr) (frame-size :i32) (data :addr) (max-data-bytes :i32) (priority :u32))
  "sceOpusSilkEncEncodeWithPriorityAndTimeout" :ret :i32 :args ((encoder :addr) (samples :addr) (frame-size :i32) (data :addr) (max-data-bytes :i32) (priority :u32) (timeout :u32) (batch-id :addr))
  "sceOpusSilkEncGetAjmContext" :ret :i32 :args ((encoder :addr) (context-id :addr))
  "sceOpusSilkEncGetSize" :ret :i32 :args ((channels :i32))
  "sceOpusSilkEncInitialize" :ret :i32 :args ((context-id :addr))
  "sceOpusSilkEncTerminate" :ret :i32 :args ((context-id :addr)))

(defhle-todo "libScePadTracker"
  "scePadTrackerCalibrate" :ret :i32 :args ()
  "scePadTrackerGetWorkingMemorySize" :ret :i32 :args ((first :addr) (second :addr))
  "scePadTrackerInit" :ret :i32 :args ((first-memory :addr) (second-memory :addr) (first :i32) (second :i32))
  "scePadTrackerReadState" :ret :i32 :args ((handle :i32) (state :addr))
  "scePadTrackerTerm" :ret :i32 :args ()
  "scePadTrackerUpdate" :ret :i32 :args ())

(defhle-todo "libScePlayGo"
  "scePlayGoGetRequiredDisc" :ret :i32 :args ((handle :i32) (type :u32) (option :addr) (out-required-disc :addr))
  "scePlayGoRequestNextChunk" :ret :i32 :args ((handle :i32) (reserved :addr))
  "scePlayGoRequestOptionalChunk" :ret :i32 :args ((handle :i32) (type :u32) (option :addr))
  "scePlayGoSetInstallSpeed2" :ret :i32 :args ((reserved :i32) (speed :u32))
  "scePlayGoSetLanguageMask" :ret :i32 :args ((handle :i32) (language-mask :u64))
  "scePlayGoSnapshot" :ret :i32 :args ((handle :i32) (filename :addr)))

(defhle-todo "libScePlayGoDialog"
  "scePlayGoDialogClose" :ret :i32 :args ()
  "scePlayGoDialogGetResult" :ret :i32 :args ((result :addr))
  "scePlayGoDialogGetStatus" :ret :i32 :args ()
  "scePlayGoDialogInitialize" :ret :i32 :args ()
  "scePlayGoDialogOpen" :ret :i32 :args ((param :addr))
  "scePlayGoDialogTerminate" :ret :i32 :args ()
  "scePlayGoDialogUpdateStatus" :ret :i32 :args ())

(defhle-todo "libScePlayerInvitationDialog"
  "scePlayerInvitationDialogClose" :ret :i32 :args ()
  "scePlayerInvitationDialogGetStatus" :ret :i32 :args ())

(defhle-todo "libScePlayerSelectionDialog"
  "scePlayerSelectionDialogClose" :ret :i32 :args ()
  "scePlayerSelectionDialogGetResult" :ret :i32 :args ((result :addr))
  "scePlayerSelectionDialogGetStatus" :ret :i32 :args ()
  "scePlayerSelectionDialogInitialize" :ret :i32 :args ()
  "scePlayerSelectionDialogOpen" :ret :i32 :args ((param :addr))
  "scePlayerSelectionDialogParamInitialize" :ret :i32 :args ((param :addr))
  "scePlayerSelectionDialogTerminate" :ret :i32 :args ()
  "scePlayerSelectionDialogUpdateStatus" :ret :i32 :args ())

(defhle-todo "libScePngDec"
  "scePngDecDecodeWithInputControl" :ret :i32 :args ((handle :addr) (param :addr) (image-info :addr)))

(defhle-todo "libScePngParser"
  "#0Imz9zU-Wgk" :ret :i32 :args ()
  "#5XfcHLzGE6E" :ret :i32 :args ()
  "#G6G-KRVQEwI" :ret :i32 :args ()
  "#MBQfjtzRyh0" :ret :i32 :args ((path :addr) (request :addr) (output :addr))
  "#ji+m7tJEFUk" :ret :i32 :args ()
  "#pLHjV7MzAKI"
  "#vJpgNFIBlCk" :ret :i32 :args ((config :addr))
  "_ZN23sceMetadataReaderWriter9pngParser17pngParserFinalizeEv" :ret :i32 :args ()
  "_ZN23sceMetadataReaderWriter9pngParser19pngParserInitializeEv" :ret :i32 :args ()
  "_ZN23sceMetadataReaderWriter9pngParser21pngParserReadMetadataERKSsRKNS_8MetadataERS3_" :ret :i32 :args ((path :addr) (request :addr) (output :addr))
  "_ZN23sceMetadataReaderWriter9pngParser22pngParserWriteMetadataERKSsRKNS_8MetadataE" :ret :i32 :args ((path :addr) (metadata :addr))
  "_ZN23sceMetadataReaderWriter9pngParser25pngParserExtractThumbnailERKSsRNS_9ThumbnailE" :ret :i32 :args ())

(defhle-todo "libSceRemoteplay"
  "#HV7jZe1frbM" :ret :i32 :args ()
  "sceRemoteplayApprove" :ret :i32 :args ()
  "sceRemoteplayClearAllRegistData" :ret :i32 :args ()
  "sceRemoteplayClearConnectHistory" :ret :i32 :args ()
  "sceRemoteplayConfirmDeviceRegist" :ret :i32 :args ()
  "sceRemoteplayDisableInputDevice" :ret :i32 :args ()
  "sceRemoteplayDisconnect" :ret :i32 :args ()
  "sceRemoteplayEnableInputDevice" :ret :i32 :args ()
  "sceRemoteplayGeneratePinCode" :ret :i32 :args ()
  "sceRemoteplayGetApMode" :ret :i32 :args ()
  "sceRemoteplayGetClientInfo" :ret :i32 :args ()
  "sceRemoteplayGetConnectHistory" :ret :i32 :args ()
  "sceRemoteplayGetConnectUserId" :ret :i32 :args ()
  "sceRemoteplayGetMbusDeviceInfo" :ret :i32 :args ()
  "sceRemoteplayGetOperationStatus" :ret :i32 :args ()
  "sceRemoteplayGetPrimaryUserId" :ret :i32 :args ()
  "sceRemoteplayGetRemoteplayStatus" :ret :i32 :args ()
  "sceRemoteplayGetRpMode" :ret :i32 :args ()
  "sceRemoteplayImeClose" :ret :i32 :args ()
  "sceRemoteplayImeFilterResult" :ret :i32 :args ()
  "sceRemoteplayImeGetEvent" :ret :i32 :args ()
  "sceRemoteplayImeNotify" :ret :i32 :args ()
  "sceRemoteplayImeNotifyEventResult" :ret :i32 :args ()
  "sceRemoteplayImeOpen" :ret :i32 :args ()
  "sceRemoteplayImeSetCaret" :ret :i32 :args ()
  "sceRemoteplayImeSetText" :ret :i32 :args ()
  "sceRemoteplayIsRemoteOskReady" :ret :i32 :args ()
  "sceRemoteplayIsRemotePlaying" :ret :i32 :args ()
  "sceRemoteplayIsRemoteViewering" :ret :i32 :args ()
  "sceRemoteplayNotifyCanWakeup" :ret :i32 :args ()
  "sceRemoteplayNotifyMbusDeviceRegistComplete" :ret :i32 :args ()
  "sceRemoteplayNotifyNpPushWakeup" :ret :i32 :args ()
  "sceRemoteplayNotifyPinCodeError" :ret :i32 :args ()
  "sceRemoteplayNotifySubmitCode" :ret :i32 :args ()
  "sceRemoteplayNotifyUserDelete" :ret :i32 :args ()
  "sceRemoteplayPrintAllRegistData" :ret :i32 :args ()
  "sceRemoteplayProhibit" :ret :i32 :args ()
  "sceRemoteplayProhibitStreaming" :ret :i32 :args ()
  "sceRemoteplayRegistCallback" :ret :i32 :args ()
  "sceRemoteplayServerLock" :ret :i32 :args ()
  "sceRemoteplayServerUnLock" :ret :i32 :args ()
  "sceRemoteplaySetApMode" :ret :i32 :args ()
  "sceRemoteplaySetLogLevel" :ret :i32 :args ()
  "sceRemoteplaySetProhibition" :ret :i32 :args ()
  "sceRemoteplaySetProhibitionForVsh" :ret :i32 :args ()
  "sceRemoteplaySetRpMode" :ret :i32 :args ()
  "sceRemoteplayUnregistCallback" :ret :i32 :args ())

(defhle-todo "libSceScreenShot"
  "sceScreenShotCapture" :ret :i32 :args ((type :u32) (result :addr) (cancel :addr) (cancel-arg :addr))
  "sceScreenShotDisable" :ret :i32 :args ()
  "sceScreenShotDisableNotification" :ret :i32 :args ()
  "sceScreenShotEnable" :ret :i32 :args ()
  "sceScreenShotEnableNotification" :ret :i32 :args ()
  "sceScreenShotGetAppInfo" :ret :i32 :args ((id :i32) (info :addr))
  "sceScreenShotGetDrcParam" :ret :i32 :args ((id :i32) (first :addr) (first-count :u64) (second :addr) (third :addr) (third-count :u64) (fourth :addr))
  "sceScreenShotIsDisabled" :ret :i32 :args ((id :i32) (is-disabled :addr))
  "sceScreenShotIsVshScreenCaptureDisabled" :ret :i32 :args ((is-disabled :addr))
  "sceScreenShotSetDrcParam" :ret :i32 :args ((param :addr))
  "sceScreenShotSetOverlayImage" :ret :i32 :args ((path :addr) (offset-x :i32) (offset-y :i32))
  "sceScreenShotSetOverlayImageWithOrigin" :ret :i32 :args ((path :addr) (offset-x :i32) (offset-y :i32) (origin :i32))
  "sceScreenShotSetParam" :ret :i32 :args ((param :addr)))

(defhle-todo "libSceShare"
  "#YPIiGz4uKOU" :ret :i32 :args ()
  "#txixe0fiPKM" :ret :i32 :args ())

(defhle-todo "libSceShareUtility"
  "sceShareUtilityAdvanceFromFileWithContentIdList" :ret :i32 :args ()
  "sceShareUtilityAdvanceFromFileWithTitleIdList" :ret :i32 :args ()
  "sceShareUtilityAdvanceGetServiceInfo" :ret :i32 :args ()
  "sceShareUtilityAdvanceInitialize" :ret :i32 :args ((argument1 :u64) (argument2 :u64))
  "sceShareUtilityAdvanceQueryServiceInfo" :ret :i32 :args ()
  "sceShareUtilityAdvanceQueryServiceInfoA" :ret :i32 :args ()
  "sceShareUtilityAdvanceResetPlayingContent" :ret :i32 :args ()
  "sceShareUtilityAdvanceSetPlayingContent" :ret :i32 :args ((argument1 :i64))
  "sceShareUtilityAdvanceSetUploadContentData" :ret :i32 :args ((argument1 :addr) (argument2 :u64))
  "sceShareUtilityAdvanceTerminate" :ret :i32 :args ()
  "sceShareUtilityAdvanceValidateContents" :ret :i32 :args ()
  "sceShareUtilityAdvanceWakeUpShareMenu" :ret :i32 :args ((argument1 :i64) (argument2 :u32))
  "sceShareUtilityAdvanceWakeUpShareMenuBroadcast" :ret :i32 :args ()
  "sceShareUtilityAdvanceWakeUpShareMenuDefault" :ret :i32 :args ()
  "sceShareUtilityAdvanceWakeUpShareMenuForShareContent" :ret :i32 :args ((argument1 :addr) (argument2 :u64))
  "sceShareUtilityInitialize" :ret :i32 :args ((argument1 :u64) (argument2 :u64))
  "sceShareUtilityInitializeEx2" :ret :i32 :args ((argument1 :u64) (argument2 :u64))
  "sceShareUtilityOpenShareMenu" :ret :i32 :args ((argument1 :i64) (argument2 :u32))
  "sceShareUtilityOpenShareMenuBroadcast" :ret :i32 :args ()
  "sceShareUtilityOpenShareMenuDefault" :ret :i32 :args ()
  "sceShareUtilityOpenShareMenuForShareContent" :ret :i32 :args ((argument1 :addr) (argument2 :u64))
  "sceShareUtilityTerminate" :ret :i32 :args ())

(defhle-todo "libSceSocialScreen"
  "sceSocialScreenCloseSeparateMode" :ret :i32 :args ()
  "sceSocialScreenConfigureSeparateMode" :ret :i32 :args ()
  "sceSocialScreenCrashDaemon" :ret :i32 :args ()
  "sceSocialScreenGetIgnoreSeparateMode" :ret :i32 :args ()
  "sceSocialScreenInitialize" :ret :i32 :args ()
  "sceSocialScreenInitializeSeparateModeParameter" :ret :i32 :args ((parameter :addr))
  "sceSocialScreenOpenSeparateMode" :ret :i32 :args ()
  "sceSocialScreenReserveHighFrameRateVideoCaptureRequest" :ret :i32 :args ()
  "sceSocialScreenSetIgnoreSeparateMode" :ret :i32 :args ()
  "sceSocialScreenSetMode" :ret :i32 :args ()
  "sceSocialScreenTerminate" :ret :i32 :args ())

(defhle-todo "libSceSocialScreenDialog"
  "sceSocialScreenDialogClose" :ret :i32 :args ()
  "sceSocialScreenDialogGetResult" :ret :i32 :args ((result :addr))
  "sceSocialScreenDialogGetStatus" :ret :i32 :args ()
  "sceSocialScreenDialogInitialize" :ret :i32 :args ()
  "sceSocialScreenDialogOpen" :ret :i32 :args ((param :addr))
  "sceSocialScreenDialogTerminate" :ret :i32 :args ()
  "sceSocialScreenDialogUpdateStatus" :ret :i32 :args ())

(defhle-todo "libSceSysmodule"
  "#5gs662NWKhE"
  "#6XFxHG0KhBg" :ret :i32 :args ((id :u32) (args :usize) (argp :addr) (flags :u32) (res :addr))
  "#9Q9uHJVfB4w"
  "#kMn8gDsKp9Y" :ret :i32 :args ((id :u32) (args :usize) (argp :addr) (flags :u32) (res :addr))
  "#uQqnJudN5fY"
  "sceSysmoduleGetModuleHandleInternal" :ret :i32 :args ((id :u32) (handle :addr))
  "sceSysmoduleIsCameraPreloaded" :ret :i32 :args ()
  "sceSysmoduleMapLibcForLibkernel" :ret :i32 :args ((handle :addr))
  "sceSysmodulePreloadModuleForLibkernel" :ret :i32 :args ())


(defhle-todo "libSceTextToSpeech"
  "#6ZLFpZLuqEk" :ret :i32 :args ((id :u32))
  "#L-pHC7qtEug" :ret :i32 :args ((id :u32) (status :addr))
  "sceTextToSpeechGetStatusImpl" :ret :i32 :args ((id :u32) (status :addr)))

(defhle-todo "libSceUlt"
  "releaseUlthreadJoin"
  "sceUltAbstractThreadFactoryCreateThread" :ret :i32 :args ()
  "sceUltAbstractThreadFactoryGetNumMaxThreads" :ret :i32 :args ()
  "sceUltAbstractThreadFactoryJoinThread" :ret :i32 :args ()
  "sceUltKernelThreadFactoryFinalize" :ret :i32 :args ()
  "sceUltKernelThreadFactoryGetFactoryPointer" :ret :i32 :args ()
  "sceUltKernelThreadFactoryInitialize" :ret :i32 :args ()
  "sceUltModuleFinalize" :ret :i32 :args ()
  "sceUltModuleInitialize" :ret :i32 :args ()
  "sceUltUlthreadFactoryFinalize" :ret :i32 :args ()
  "sceUltUlthreadFactoryGetFactoryPointer" :ret :i32 :args ()
  "sceUltUlthreadFactoryGetWorkAreaSize" :ret :i32 :args ()
  "sceUltUlthreadFactoryInitialize" :ret :i32 :args ()
  "ulthreadRunner")

(defhle-todo "libSceUsbStorage"
  "#267oD-IF+8k" :ret :i32 :args ()
  "#96s31EeG0LM" :ret :i32 :args ()
  "#AIyv-u-8w0s" :ret :i32 :args ()
  "#FhdRv3K4EMQ" :ret :i32 :args ()
  "#H6axEciG5Gw" :ret :i32 :args ()
  "#IgVY6sHaVuE" :ret :i32 :args ()
  "#O6+fXKZS62g" :ret :i32 :args ()
  "#OhsV6P0FD5A" :ret :i32 :args ()
  "#PsB2k0hnCRo" :ret :i32 :args ()
  "#W+CjjL0iEmU" :ret :i32 :args ()
  "#W5e8Vxa9OCI" :ret :i32 :args ()
  "#W6xoHROgu6w" :ret :i32 :args ()
  "#XMDFDnkOilA" :ret :i32 :args ()
  "#d5QHvMfsCx0" :ret :i32 :args ()
  "#dVQFgpSzA2I" :ret :i32 :args ()
  "#jjKZ79juYfE" :ret :i32 :args ()
  "#jl++fwrnXXI" :ret :i32 :args ()
  "#jpS2TJZhsRU" :ret :i32 :args ()
  "#jqw6RT84rQI" :ret :i32 :args ()
  "#kzxjYuKrhv0" :ret :i32 :args ()
  "#rZgSodboauI" :ret :i32 :args ()
  "#uXZqnG02MiM" :ret :i32 :args ()
  "#yct-absP9LM" :ret :i32 :args ()
  "Monitor"
  "sceUsbStorageCheckSystemDefaultMountPoint" :ret :i32 :args ()
  "sceUsbStorageClearFakeMapLockForDebug" :ret :i32 :args ()
  "sceUsbStorageClearFakeWriteProtection" :ret :i32 :args ()
  "sceUsbStorageGetDeviceInfo" :ret :i32 :args ((device :u32) (info :addr))
  "sceUsbStorageGetDeviceList" :ret :i32 :args ((devices :addr) (count :addr))
  "sceUsbStorageGetMountPointOfShellCore" :ret :i32 :args ((device :u32) (mount-point :addr))
  "sceUsbStorageGetdentsClose" :ret :i32 :args ((fd :i32))
  "sceUsbStorageGetdentsOpen" :ret :i32 :args ((device :u32) (fd :addr) (buffer-size :addr))
  "sceUsbStorageGetdentsRead" :ret :i32 :args ((fd :i32) (buffer :addr) (buffer-size :u64) (bytes-read :addr))
  "sceUsbStorageInit" :ret :i32 :args ((attr :addr))
  "sceUsbStorageIsExist" :ret :bool :args ((device :u32) (directory :addr) (exists :addr))
  "sceUsbStorageRegisterCallback" :ret :i32 :args ((event-type :i32) (callback :addr) (arg :addr))
  "sceUsbStorageRegisterCallbackForMapAvailable" :ret :i32 :args ((device :u32) (directory :addr) (callback :addr) (arg :addr))
  "sceUsbStorageRegisterCallbackForMapUnavailable" :ret :i32 :args ((device :u32) (directory :addr) (callback :addr) (arg :addr))
  "sceUsbStorageRequestMap" :ret :i32 :args ((device :u32) (directory :addr) (flags :i32) (volume-size :u64) (mount-point :addr) (mount-id :addr))
  "sceUsbStorageRequestMapWSB" :ret :i32 :args ((device :u32) (subpath :addr) (flags :i32) (unknown :i32) (mount-path :addr) (status :addr))
  "sceUsbStorageRequestUnmap" :ret :i32 :args ((device :u32) (directory :addr))
  "sceUsbStorageSetFakeMapLockForDebug" :ret :i32 :args ()
  "sceUsbStorageSetFakeWriteProtection" :ret :i32 :args ()
  "sceUsbStorageTerm" :ret :i32 :args ()
  "sceUsbStorageUnregisterCallback" :ret :i32 :args ((event-type :i32) (callback :addr))
  "sceUsbStorageUnregisterCallbackForMapAvailable" :ret :i32 :args ((device :u32) (directory :addr) (callback :addr))
  "sceUsbStorageUnregisterCallbackForMapUnavailable" :ret :i32 :args ((device :u32) (directory :addr) (callback :addr)))

(defhle-todo "libSceUsbStorageDialog"
  "sceUsbStorageDialogClose" :ret :i32 :args ()
  "sceUsbStorageDialogGetResult" :ret :i32 :args ((result :addr))
  "sceUsbStorageDialogGetStatus" :ret :i32 :args ()
  "sceUsbStorageDialogInitialize" :ret :i32 :args ()
  "sceUsbStorageDialogOpen" :ret :i32 :args ((param :addr))
  "sceUsbStorageDialogTerminate" :ret :i32 :args ()
  "sceUsbStorageDialogUpdateStatus" :ret :i32 :args ())

(defhle-todo "libSceVideoOut"
  "#+ZuoGRI+U-g" :ret :i32 :args ()
  "#-5AIEU9+11g" :ret :i32 :args ()
  "#-7inAKRfvfE" :ret :i32 :args ()
  "#0y3VgFMy99k" :ret :i32 :args ()
  "#1r0tse0IXgU" :ret :i32 :args ()
  "#24GHCH4jyzU" :ret :i32 :args ()
  "#32RkOEsOvQE" :ret :i32 :args ()
  "#3xrSV8U0Hsg" :ret :i32 :args ()
  "#7ZOVeum-aAg" :ret :i32 :args ()
  "#8nnuVJFfTaM" :ret :i32 :args ()
  "#96hq3WwT3DE" :ret :i32 :args ()
  "#99wK8O6hGtY" :ret :i32 :args ()
  "#9ho7J3ihMlg" :ret :i32 :args ()
  "#9jqDAT2tPAg" :ret :i32 :args ()
  "#B8siTU85n8M" :ret :i32 :args ()
  "#BIfepC2zRH4" :ret :i32 :args ()
  "#DFNafp+tWs8" :ret :i32 :args ()
  "#Ek7XQBAkFYA" :ret :i32 :args ()
  "#F3cj7Bea07w" :ret :i32 :args ()
  "#G0FPxnpizUc" :ret :i32 :args ()
  "#IQMqDChUkMM" :ret :i32 :args ()
  "#IkyDS23qu4g" :ret :i32 :args ()
  "#InORxXcUzR8" :ret :i32 :args ()
  "#JDjWoYVTvdk" :ret :i32 :args ()
  "#Ji+6MtHGDHU" :ret :i32 :args ()
  "#JpVPYbAVxRQ" :ret :i32 :args ()
  "#KEOpdUvfQHQ" :ret :i32 :args ()
  "#LMgBlt8J+8A" :ret :i32 :args ()
  "#M4lTPTxoeN0" :ret :i32 :args ()
  "#MuM1bZDAvV8" :ret :i32 :args ()
  "#N0AyfJuu8-w" :ret :i32 :args ()
  "#NyVCSlocu3k" :ret :i32 :args ()
  "#OWn+sZtXKbg" :ret :i32 :args ()
  "#P5a32OulZQk" :ret :i32 :args ()
  "#P96+z-0vEqs" :ret :i32 :args ()
  "#QLfXO66LPcI" :ret :i32 :args ()
  "#RGGakYPkFIo" :ret :i32 :args ()
  "#UW7CnswVJFQ" :ret :i32 :args ()
  "#VKBIGfxIuAA" :ret :i32 :args ()
  "#Wu+K43K3ToE" :ret :i32 :args ()
  "#XGIE4BsuS6A" :ret :i32 :args ()
  "#aB6EqO5VB38" :ret :i32 :args ()
  "#d7eh3psk1J8" :ret :i32 :args ()
  "#fWJeR0LHh1s" :ret :i32 :args ()
  "#gQwfLPPIZQ8" :ret :i32 :args ()
  "#iUybgvm4EPM" :ret :i32 :args ()
  "#koLWa3yaO-8" :ret :i32 :args ()
  "#l-NHggThj7U" :ret :i32 :args ()
  "#nrZ1di4tauc" :ret :i32 :args ()
  "#oNJ4gsibB6c" :ret :i32 :args ()
  "#pTxsULu4Nh0" :ret :i32 :args ()
  "#q9HFykGcuWU" :ret :i32 :args ()
  "#qWRDqFaC9GE" :ret :i32 :args ()
  "#rJmjlPlreu4" :ret :i32 :args ()
  "#spvjek0G4es" :ret :i32 :args ()
  "#tHObJYt1qSM" :ret :i32 :args ()
  "#udcfTO7aAyM" :ret :i32 :args ()
  "#v9gmbZSAovI" :ret :i32 :args ()
  "#vXMpe7Murfc" :ret :i32 :args ()
  "#wKJpFhCTrX0" :ret :i32 :args ()
  "#wZI4fmUJMlw" :ret :i32 :args ()
  "#xqlbOlrMbBs" :ret :i32 :args ()
  "#yGMBA0AKcgQ" :ret :i32 :args ()
  "#yoK0AjkkBkI" :ret :i32 :args ()
  "#ys239q8VgXY" :ret :i32 :args ()
  "sceDbgVideoOutAddOutputModeVr60Privilege" :ret :i32 :args ()
  "sceVideoOutAddBuffer" :ret :i32 :args ()
  "sceVideoOutAddBuffer4k2kPrivilege" :ret :i32 :args ()
  "sceVideoOutAddBufferAnisoPrivilege" :ret :i32 :args ()
  "sceVideoOutAddBufferAttributeOption" :ret :void :args ((attribute :addr) (option :u64))
  "sceVideoOutAddBufferHdrPrivilege" :ret :i32 :args ()
  "sceVideoOutAddBufferYccPrivilege" :ret :i32 :args ()
  "sceVideoOutAddDisplayPositionEvent" :ret :i32 :args ((eq :i64) (handle :i32) (udata :addr))
  "sceVideoOutAddDriver" :ret :i32 :args ()
  "sceVideoOutAddOutputModeEvent" :ret :i32 :args ((eq :i64) (handle :i32) (udata :addr))
  "sceVideoOutAddPreVblankStartEvent" :ret :i32 :args ((eq :i64) (handle :i32) (udata :addr))
  "sceVideoOutAddS3dHmdPrivilege" :ret :i32 :args ()
  "sceVideoOutAddSetModeEvent" :ret :i32 :args ((eq :i64) (handle :i32) (udata :addr))
  "sceVideoOutAddStereoBuffer" :ret :i32 :args ()
  "sceVideoOutAddVrrActiveStatusEvent" :ret :i32 :args ((eq :i64) (handle :i32) (udata :addr))
  "sceVideoOutAddVrrStatusFlagsPrivilege" :ret :i32 :args ()
  "sceVideoOutAdjustColor2_" :ret :i32 :args ()
  "sceVideoOutAdjustColorSpaceConversion" :ret :i32 :args ((handle :i32) (settings :addr))
  "sceVideoOutAdjustColorSpaceConversion_" :ret :i32 :args ((handle :i32) (settings :addr) (settings-size :u32))
  "sceVideoOutAdjustColor_" :ret :i32 :args ((handle :i32) (settings :addr) (settings-size :u32))
  "sceVideoOutAllowOutputResolutionWqhdDetection" :ret :i32 :args ((handle :i32))
  "sceVideoOutClearFlipMaster" :ret :i32 :args ((handle :i32))
  "sceVideoOutClearVrrMaster" :ret :i32 :args ()
  "sceVideoOutColorSpaceConversionSettingsSetDefaultSdrToHdrConversion" :ret :i32 :args ((settings :addr))
  "sceVideoOutColorSpaceConversionSettingsSetDefaultSdrToHdrConversion_" :ret :i32 :args ((settings :addr) (settings-size :u32))
  "sceVideoOutColorSpaceConversionSettingsSetSdrToHdrConversion" :ret :i32 :args ((settings :addr) (luma-scale :f32) (option :u32))
  "sceVideoOutColorSpaceConversionSettingsSetSdrToHdrConversion_" :ret :i32 :args ((settings :addr) (luma-scale :f32) (option :u32) (settings-size :u32))
  "sceVideoOutConfigureLayout" :ret :i32 :args ()
  "sceVideoOutConfigureOptionsInitialize_" :ret :i32 :args ()
  "sceVideoOutConfigureOutputEx" :ret :i32 :args ()
  "sceVideoOutConfigureOutputModeExSubmitDoneUnsafe_" :ret :i32 :args ()
  "sceVideoOutConfigureOutputModeEx_" :ret :i32 :args ()
  "sceVideoOutControlHdcpEncryption" :ret :i32 :args ()
  "sceVideoOutCursorDisable" :ret :i32 :args ((a0 :i32) (a1 :i32))
  "sceVideoOutCursorEnable" :ret :i32 :args ((a0 :i32) (a1 :i32) (a2 :addr))
  "sceVideoOutCursorIsUpdatePending" :ret :i32 :args ()
  "sceVideoOutCursorSet2xMagnify" :ret :i32 :args ((a0 :i32) (a1 :i32) (a2 :bool))
  "sceVideoOutCursorSetHotSpot" :ret :i32 :args ((a0 :i32) (a1 :i32) (a2 :u32) (a3 :u32))
  "sceVideoOutCursorSetImageAddress" :ret :i32 :args ((a0 :i32) (a1 :i32) (a2 :addr))
  "sceVideoOutCursorSetPosition" :ret :i32 :args ((a0 :i32) (a1 :i32) (a2 :u32) (a3 :u32))
  "sceVideoOutCursorSetPositionStereo" :ret :i32 :args ()
  "sceVideoOutCurveSamplePointsCalc_" :ret :i32 :args ()
  "sceVideoOutDebugAddVrrPrivilege" :ret :i32 :args ()
  "sceVideoOutDebugBlankPipe" :ret :i32 :args ()
  "sceVideoOutDebugLatencyMeasureGetLatestLatency" :ret :i32 :args ()
  "sceVideoOutDebugReadCrc" :ret :i32 :args ()
  "sceVideoOutDebugSetDrr" :ret :i32 :args ()
  "sceVideoOutDebugSetGlobalAlpha" :ret :i32 :args ()
  "sceVideoOutDebugTriggerRefresh" :ret :i32 :args ()
  "sceVideoOutDeleteDisplayPositionEvent" :ret :i32 :args ((eq :i64) (handle :i32))
  "sceVideoOutDeleteDriver" :ret :i32 :args ()
  "sceVideoOutDeleteOutputModeEvent" :ret :i32 :args ((eq :i64) (handle :i32))
  "sceVideoOutDeletePreVblankStartEvent" :ret :i32 :args ((eq :i64) (handle :i32))
  "sceVideoOutDeleteSetModeEvent" :ret :i32 :args ((eq :i64) (handle :i32))
  "sceVideoOutDeleteVrrActiveStatusEvent" :ret :i32 :args ((eq :i64) (handle :i32))
  "sceVideoOutDriverAddEvent" :ret :i32 :args ()
  "sceVideoOutDriverDecrementBufferLabel" :ret :i32 :args ()
  "sceVideoOutDriverDeleteEvent" :ret :i32 :args ()
  "sceVideoOutDriverGetBufferLabelAddress" :ret :i32 :args ()
  "sceVideoOutDriverGetEopHandle" :ret :i32 :args ()
  "sceVideoOutDriverGetFinishedEopHandle" :ret :i32 :args ()
  "sceVideoOutDriverGetLatestEopHandle" :ret :i32 :args ()
  "sceVideoOutDriverIncrementBufferLabel" :ret :i32 :args ()
  "sceVideoOutDriverResetBufferLabel" :ret :i32 :args ()
  "sceVideoOutDriverTriggerEvent" :ret :i32 :args ()
  "sceVideoOutGetBufferInformation" :ret :i32 :args ()
  "sceVideoOutGetCoredumpOutputMode" :ret :i32 :args ()
  "sceVideoOutGetCurrentOutputMode_" :ret :i32 :args ((bus :u64) (mode :addr))
  "sceVideoOutGetDeviceCapabilityInfo_" :ret :i32 :args ((handle :i32) (info :addr) (size :u64))
  "sceVideoOutGetDeviceInfoExOts_" :ret :i32 :args ()
  "sceVideoOutGetDeviceInfoEx_" :ret :i32 :args ((handle :i32) (reserved :addr) (info :addr) (size :u32))
  "sceVideoOutGetFlipStatusNative" :ret :i32 :args ((handle :i32) (status :addr))
  "sceVideoOutGetHandleByBus" :ret :i32 :args ()
  "sceVideoOutGetHdmiKsvList_" :ret :i32 :args ()
  "sceVideoOutGetHdmiMonitorInfoNoMask_" :ret :i32 :args ()
  "sceVideoOutGetHdmiMonitorInfo_" :ret :i32 :args ()
  "sceVideoOutGetHdmiRawEdid_" :ret :i32 :args ()
  "sceVideoOutGetMonitorInfo" :ret :i32 :args ()
  "sceVideoOutGetOutputStatusEx" :ret :i32 :args ((handle :i32) (status :addr))
  "sceVideoOutGetOutputStatusWithVrr" :ret :i32 :args ((handle :i32) (status :addr))
  "sceVideoOutGetPipelineStatus" :ret :i32 :args ((out :addr) (reserved :u64))
  "sceVideoOutGetPortStatusInfo" :ret :i32 :args ()
  "sceVideoOutGetPortStatusInfoByBusSpecifier_" :ret :i32 :args ()
  "sceVideoOutGetPortStatusInfo_" :ret :i32 :args ()
  "sceVideoOutGetStatusForWebcore" :ret :i32 :args ()
  "sceVideoOutGetVideoOutModeByBusSpecifier_" :ret :i32 :args ()
  "sceVideoOutHdmiMonitorInfoIsSupportedHdcpVersion" :ret :i32 :args ()
  "sceVideoOutHdmiMonitorInfoIsSupportedVideoOutMode_" :ret :i32 :args ()
  "sceVideoOutInitializeOutputOptions" :ret :i32 :args ((options :addr))
  "sceVideoOutLatencyControlWaitBeforeInput" :ret :i32 :args ((handle :i32))
  "sceVideoOutLatencyMeasureSetStartPoint" :ret :i32 :args ((handle :i32) (point :u32))
  "sceVideoOutLatencyMeasureSetStartPointAuto" :ret :i32 :args ()
  "sceVideoOutLockBuffer" :ret :i32 :args ()
  "sceVideoOutPostProcessorAddCallback" :ret :i32 :args ()
  "sceVideoOutPostProcessorRemoveCallback" :ret :i32 :args ()
  "sceVideoOutRazorAddCallback" :ret :i32 :args ()
  "sceVideoOutRazorRecallCallbacks" :ret :i32 :args ()
  "sceVideoOutRazorRemoveCallback" :ret :i32 :args ()
  "sceVideoOutRegisterBufferAttribute" :ret :i32 :args ()
  "sceVideoOutRegisterStereoBuffers" :ret :i32 :args ()
  "sceVideoOutRemoveBuffer" :ret :i32 :args ()
  "sceVideoOutRemoveBufferAttributeOption" :ret :void :args ((attribute :addr) (option :u64))
  "sceVideoOutSetAlphaControl" :ret :i32 :args ((handle :i32) (enable :i32) (alpha :u32) (control :addr) (reserved :addr))
  "sceVideoOutSetBlankAfterResume" :ret :i32 :args ()
  "sceVideoOutSetConfigurationMode" :ret :i32 :args ()
  "sceVideoOutSetContentDynamicRange" :ret :i32 :args ((range :u32) (record :addr))
  "sceVideoOutSetContentType" :ret :i32 :args ((type :u32) (record :addr))
  "sceVideoOutSetDisplayEventPosition" :ret :i32 :args ()
  "sceVideoOutSetDrrMonitorCapability" :ret :i32 :args ()
  "sceVideoOutSetFlipMaster" :ret :i32 :args ((handle :i32) (master-handle :i32))
  "sceVideoOutSetGamutMetadata_" :ret :i32 :args ()
  "sceVideoOutSetGlobalAlpha" :ret :i32 :args ((handle :i32) (enable :i32) (alpha :u32))
  "sceVideoOutSetGlobalBlendSpace" :ret :i32 :args ((handle :i32) (space :u32) (option :u32))
  "sceVideoOutSetToneMap_" :ret :i32 :args ()
  "sceVideoOutSetVrrMaster" :ret :i32 :args ()
  "sceVideoOutSubmitChangeBufferAttribute" :ret :i32 :args ((handle :i32) (set-index :i32) (attribute :addr))
  "sceVideoOutSubmitEopFlip" :ret :i32 :args ((handle :i32) (index :i32) (flip-mode :i32) (flip-arg :i64) (token :addr))
  "sceVideoOutSysAddFlipEvent" :ret :i32 :args ()
  "sceVideoOutSysAddSetModeEvent" :ret :i32 :args ()
  "sceVideoOutSysAddSetModeEvent2" :ret :i32 :args ((eq :i64) (index :i32) (udata :addr))
  "sceVideoOutSysAddVblankEvent" :ret :i32 :args ()
  "sceVideoOutSysAddVblankEvent2" :ret :i32 :args ()
  "sceVideoOutSysChangePipelineLayout" :ret :i32 :args ()
  "sceVideoOutSysClose" :ret :i32 :args ()
  "sceVideoOutSysConfigureLayout" :ret :i32 :args ()
  "sceVideoOutSysConfigureOutput" :ret :i32 :args ()
  "sceVideoOutSysConfigureOutputMode" :ret :i32 :args ()
  "sceVideoOutSysCursorDisable" :ret :i32 :args ()
  "sceVideoOutSysCursorEnable" :ret :i32 :args ()
  "sceVideoOutSysCursorIsUpdatePending" :ret :i32 :args ()
  "sceVideoOutSysCursorObtain" :ret :i32 :args ()
  "sceVideoOutSysCursorRelease" :ret :i32 :args ()
  "sceVideoOutSysCursorSetPosition" :ret :i32 :args ()
  "sceVideoOutSysCursorSetSize" :ret :i32 :args ()
  "sceVideoOutSysDeleteFlipEvent" :ret :i32 :args ()
  "sceVideoOutSysDeleteVblankEvent" :ret :i32 :args ()
  "sceVideoOutSysDeleteVblankEvent2" :ret :i32 :args ()
  "sceVideoOutSysFloatPort" :ret :i32 :args ()
  "sceVideoOutSysGetBus" :ret :i32 :args ((handle :i32))
  "sceVideoOutSysGetColorConversionStatus" :ret :i32 :args ()
  "sceVideoOutSysGetCurrentOutputMode" :ret :i32 :args ()
  "sceVideoOutSysGetCursorInfo" :ret :i32 :args ()
  "sceVideoOutSysGetDeviceInfo" :ret :i32 :args ()
  "sceVideoOutSysGetFlipStatus" :ret :i32 :args ()
  "sceVideoOutSysGetKsvList" :ret :i32 :args ()
  "sceVideoOutSysGetMonitorInfo" :ret :i32 :args ()
  "sceVideoOutSysGetMonitorInfo_" :ret :i32 :args ()
  "sceVideoOutSysGetOutputStatus" :ret :i32 :args ()
  "sceVideoOutSysGetOutputStatusEx" :ret :i32 :args ()
  "sceVideoOutSysGetPipelineStatus" :ret :i32 :args ()
  "sceVideoOutSysGetResolutionStatus" :ret :i32 :args ()
  "sceVideoOutSysGetResolutionStatus2" :ret :i32 :args ()
  "sceVideoOutSysGetVblankStatus" :ret :i32 :args ()
  "sceVideoOutSysGetVblankStatus2" :ret :i32 :args ()
  "sceVideoOutSysGetVideoOutModeByBusSpecifier" :ret :i32 :args ()
  "sceVideoOutSysHdmiMonitorInfoIsMorpheus" :ret :i32 :args ()
  "sceVideoOutSysInitMode" :ret :void :args ((mode :addr))
  "sceVideoOutSysIsModeS3d" :ret :i32 :args ((mode :addr))
  "sceVideoOutSysIsOutputSupported" :ret :i32 :args ()
  "sceVideoOutSysIsSupportedByMonitorInfo_" :ret :i32 :args ()
  "sceVideoOutSysIsUserStatusHdr" :ret :i32 :args ()
  "sceVideoOutSysIsUserStatusSystemDefault" :ret :i32 :args ()
  "sceVideoOutSysIsUserStatusVr" :ret :i32 :args ()
  "sceVideoOutSysLatencyMeasureGetLatestLatency" :ret :i32 :args ()
  "sceVideoOutSysModeIsHdr" :ret :i32 :args ((mode :addr))
  "sceVideoOutSysModeIsSystemDefault" :ret :i32 :args ((mode :addr))
  "sceVideoOutSysModeIsVr" :ret :i32 :args ((mode :addr))
  "sceVideoOutSysModeIsVrLegacy" :ret :i32 :args ((mode :addr))
  "sceVideoOutSysModeIsVrNative" :ret :i32 :args ((mode :addr))
  "sceVideoOutSysOpenInternal" :ret :i32 :args ()
  "sceVideoOutSysOpenPostProcessor" :ret :i32 :args ()
  "sceVideoOutSysOpenVrNative" :ret :i32 :args ()
  "sceVideoOutSysReadCrc" :ret :i32 :args ()
  "sceVideoOutSysReadCrc64" :ret :i32 :args ()
  "sceVideoOutSysResetAtGpuReset" :ret :i32 :args ()
  "sceVideoOutSysSetBusTransfer" :ret :i32 :args ()
  "sceVideoOutSysSetColorMode" :ret :i32 :args ()
  "sceVideoOutSysSetDcePipeMode" :ret :i32 :args ()
  "sceVideoOutSysSetDimmer" :ret :i32 :args ()
  "sceVideoOutSysSetDimmer2" :ret :i32 :args ()
  "sceVideoOutSysSetDrrPeg" :ret :i32 :args ()
  "sceVideoOutSysSetDrrPegRefreshRate" :ret :i32 :args ()
  "sceVideoOutSysSetHdcpEncryption" :ret :i32 :args ()
  "sceVideoOutSysSetHdrMetadata" :ret :i32 :args ()
  "sceVideoOutSysSetOverscanRatio" :ret :i32 :args ()
  "sceVideoOutSysSetVrrSetting" :ret :i32 :args ()
  "sceVideoOutSysUpdateDisplayParameter" :ret :i32 :args ()
  "sceVideoOutSysUpdatePrivilege" :ret :i32 :args ()
  "sceVideoOutSysUpdateRenderingMode" :ret :i32 :args ()
  "sceVideoOutUnlockBuffer" :ret :i32 :args ()
  "sceVideoOutUnregisterBufferAttribute" :ret :i32 :args ())

(defhle-todo "libSceVideoOutSecondary"
  "#KJWkt9y7YC4" :ret :i32 :args ()
  "#s+isXKLpwS0" :ret :i32 :args ())

(defhle-todo "libSceVideoRecording"
  "sceVideoRecordingClose" :ret :i32 :args ((discard :i32))
  "sceVideoRecordingGetStatus" :ret :i32 :args ()
  "sceVideoRecordingOpen2" :ret :i32 :args ((path :addr) (param :addr) (heap :addr) (heap-size :i32))
  "sceVideoRecordingQueryMemSize2" :ret :i32 :args ((param :addr))
  "sceVideoRecordingSetInfo" :ret :i32 :args ((info :i32) (data :addr) (size :usize))
  "sceVideoRecordingStart" :ret :i32 :args ()
  "sceVideoRecordingStop" :ret :i32 :args ())

(defhle-todo "libSceVideoRecording.native"
  "#26XG0o9fx8Q" :ret :i32 :args ()
  "#WT4aTfe5OYk" :ret :i32 :args ()
  "#iYtbtBx4jvE" :ret :i32 :args ()
  "sceVideoRecordingCopyBGRAtoP010" :ret :i32 :args ()
  "sceVideoRecordingDisableScanInEncode" :ret :i32 :args ()
  "sceVideoRecordingEnableScanInEncode" :ret :i32 :args ()
  "sceVideoRecordingFinalizeByAppId" :ret :i32 :args ((app-id :i32) (argument2 :u32))
  "sceVideoRecordingFinalizeByHandle" :ret :i32 :args ((handle :addr) (argument2 :u32))
  "sceVideoRecordingGetCountScanInAction" :ret :i32 :args ((count :addr))
  "sceVideoRecordingGetFinalizeActiveInfo" :ret :i32 :args ((info :addr))
  "sceVideoRecordingGetFormatByAppId" :ret :i32 :args ((app-id :i32))
  "sceVideoRecordingGetFormatExtensionByAppId" :ret :i32 :args ((app-id :i32) (extension :addr) (size :usize))
  "sceVideoRecordingGetRecordedDurationByAppId" :ret :i32 :args ((app-id :i32))
  "sceVideoRecordingGetRecordedDurationByHandle" :ret :i32 :args ((handle :addr))
  "sceVideoRecordingGetStatusByAppId" :ret :i32 :args ((app-id :i32))
  "sceVideoRecordingGetStatusByHandle" :ret :i32 :args ((handle :addr))
  "sceVideoRecordingIsProfileChangeSupported" :ret :i32 :args ((supported :addr))
  "sceVideoRecordingOpenByRAFeatureId" :ret :i32 :args ()
  "sceVideoRecordingResetRecordedData" :ret :i32 :args ()
  "sceVideoRecordingRestModeProcessStop" :ret :i32 :args ()
  "sceVideoRecordingSetCopyrightImage" :ret :i32 :args ()
  "sceVideoRecordingSetInfoByHandle" :ret :i32 :args ((handle :addr))
  "sceVideoRecordingSetPrivacyImage" :ret :i32 :args ((argument1 :addr) (argument2 :addr) (mode :u32))
  "sceVideoRecordingSetProfileLimit" :ret :i32 :args ((limit :u32))
  "sceVideoRecordingSetResourceStateByHandle" :ret :i32 :args ((handle :addr) (state :u32))
  "sceVideoRecordingStartByHandle" :ret :i32 :args ((handle :addr))
  "sceVideoRecordingStopByHandle" :ret :i32 :args ((handle :addr)))

(defhle-todo "libSceVideodec"
  "sceVideodecCreateDecoder" :ret :i32 :args ((config :addr) (resource :addr) (ctrl :addr))
  "sceVideodecDecode" :ret :i32 :args ((ctrl :addr) (input :addr) (frame-buffer :addr) (picture :addr))
  "sceVideodecDeleteDecoder" :ret :i32 :args ((ctrl :addr))
  "sceVideodecFlush" :ret :i32 :args ((ctrl :addr) (frame-buffer :addr) (picture :addr))
  "sceVideodecMapMemory" :ret :i32 :args ((ctrl :addr) (memory :addr))
  "sceVideodecQueryResourceInfo" :ret :i32 :args ((config :addr) (resource :addr))
  "sceVideodecReset" :ret :i32 :args ((ctrl :addr)))

(defhle-todo "libSceVideodec2"
  "sceVideodec2CreateDecoderBid" :ret :i32 :args ((bid :u32) (config :addr) (memory :addr) (handle :addr))
  "sceVideodec2DecodeFirstSlice" :ret :i32 :args ()
  "sceVideodec2DecodeNextSlice" :ret :i32 :args ()
  "sceVideodec2GetHevcPictureInfo" "sceVideodec2GetVp9PictureInfo"
  "sceVideodec2InitLibrary" :ret :i32 :args ()
  "sceVideodec2MapDirectMemory" :ret :i32 :args ((a0 :addr) (a1 :addr))
  "sceVideodec2PresetDecoderConfigInfo" :ret :i32 :args ()
  "sceVideodec2PresetDecoderConfigInfoAvc" :ret :i32 :args ()
  "sceVideodec2PresetDecoderConfigInfoHevc" :ret :i32 :args ()
  "sceVideodec2PresetDecoderConfigInfoVp9" :ret :i32 :args ()
  "sceVideodec2QueryDecoderInfo" :ret :i32 :args ()
  "sceVideodec2QueryLibraryInfo" :ret :i32 :args ()
  "sceVideodec2SyncAllSlice" :ret :i32 :args ()
  "sceVideodec2TermLibrary" :ret :i32 :args ())

(defhle-todo "libSceVoice"
  "sceVoiceDisableChat" :ret :i32 :args ()
  "sceVoiceEnableChat" :ret :i32 :args ())

(defhle-todo "libSceVoiceChat"
  "sceVoiceChatAbortRequest" :ret :i32 :args ((request-id :i32))
  "sceVoiceChatCreateRequest" :ret :i32 :args ((a :addr) (b :addr))
  "sceVoiceChatDeleteRequest" :ret :i32 :args ((request-id :i32))
  "sceVoiceChatGetActiveChannel" :ret :i32 :args ((channel :addr))
  "sceVoiceChatGetChannelMemberActiveChannelMatchingState" :ret :i32 :args ((a :addr) (b :addr))
  "sceVoiceChatGetChannelMemberVoiceConnectionState" :ret :i32 :args ((a :addr) (b :addr))
  "sceVoiceChatGetChatChannelMemberInfoList" :ret :i32 :args ((a :addr) (b :addr))
  "sceVoiceChatGetChatGroupMemberInfoList" :ret :i32 :args ((a :addr) (b :addr))
  "sceVoiceChatGetMicState" :ret :i32 :args ((state :addr))
  "sceVoiceChatGetUserVoiceVolumeGain" :ret :i32 :args ((a :addr) (gain :addr))
  "sceVoiceChatInitialize" :ret :i32 :args ((param :addr))
  "sceVoiceChatProcessEvent" :ret :i32 :args ()
  "sceVoiceChatRegisterChannelEventHandler" :ret :i32 :args ((a :addr) (b :addr))
  "sceVoiceChatRegisterDaemonEventHandler" :ret :i32 :args ((a :addr) (b :addr))
  "sceVoiceChatRegisterHandlers" :ret :i32 :args ((handlers :addr) (user-arg :addr))
  "sceVoiceChatRegisterMemberEventHandler" :ret :i32 :args ((a :addr) (b :addr))
  "sceVoiceChatRegisterMicEventHandler" :ret :i32 :args ((user-id :i32) (handler :addr) (user-arg :addr))
  "sceVoiceChatRegisterMicEventHandler2" :ret :i32 :args ()
  "sceVoiceChatRegisterPartyUserStateChangedHandler" :ret :i32 :args ((a :addr) (b :addr))
  "sceVoiceChatRegisterVoiceEventHandler" :ret :i32 :args ((a :addr) (b :addr))
  "sceVoiceChatRequest0" :ret :i32 :args ((request-id :i32) (a :addr) (b :addr))
  "sceVoiceChatRequest1" :ret :i32 :args ((request-id :i32) (a :addr) (b :addr))
  "sceVoiceChatRequestAcsTts" :ret :i32 :args ((request-id :i32) (a :addr) (b :addr))
  "sceVoiceChatRequestAction" :ret :i32 :args ((request-id :i32) (a :addr) (b :addr))
  "sceVoiceChatRequestCreateGameSessionVoiceChatChannel" :ret :i32 :args ((request-id :i32) (a :addr) (b :addr))
  "sceVoiceChatRequestCreatePlayerSessionVoiceChatChannel" :ret :i32 :args ((request-id :i32) (a :addr) (b :addr))
  "sceVoiceChatRequestCreateVoiceChatGroup" :ret :i32 :args ((request-id :i32) (a :addr) (b :addr))
  "sceVoiceChatRequestDeleteGameSessionVoiceChatChannel" :ret :i32 :args ((request-id :i32) (a :addr) (b :addr))
  "sceVoiceChatRequestDeletePlayerSessionVoiceChatChannel" :ret :i32 :args ((request-id :i32) (a :addr) (b :addr))
  "sceVoiceChatRequestDeleteVoiceChatGroup" :ret :i32 :args ((request-id :i32) (a :addr) (b :addr))
  "sceVoiceChatRequestJoinGameSessionVoiceChatChannel" :ret :i32 :args ((request-id :i32) (a :addr) (b :addr))
  "sceVoiceChatRequestJoinPlayerSessionVoiceChatChannel" :ret :i32 :args ((request-id :i32) (a :addr) (b :addr))
  "sceVoiceChatRequestJoinVoiceChatGroup" :ret :i32 :args ((request-id :i32) (a :addr) (b :addr))
  "sceVoiceChatRequestLeaveGameSessionVoiceChatChannel" :ret :i32 :args ((request-id :i32) (a :addr) (b :addr))
  "sceVoiceChatRequestLeavePlayerSessionVoiceChatChannel" :ret :i32 :args ((request-id :i32) (a :addr) (b :addr))
  "sceVoiceChatRequestLeaveVoiceChatGroup" :ret :i32 :args ((request-id :i32) (a :addr) (b :addr))
  "sceVoiceChatRequestRegisterSession" :ret :i32 :args ((request-id :i32) (a :addr) (b :addr))
  "sceVoiceChatRequestSetMemberVolume" :ret :i32 :args ((request-id :i32) (a :addr) (b :addr))
  "sceVoiceChatRequestUnregisterSession" :ret :i32 :args ((request-id :i32) (a :addr) (b :addr))
  "sceVoiceChatRequestUpdateGameSessionVoiceChatChannelName" :ret :i32 :args ((request-id :i32) (a :addr) (b :addr))
  "sceVoiceChatRequestUpdatePlayerSessionVoiceChatChannelName" :ret :i32 :args ((request-id :i32) (a :addr) (b :addr))
  "sceVoiceChatSetUserVoiceVolumeGain" :ret :i32 :args ((a :addr) (gain :i32))
  "sceVoiceChatStartAccessibilityEvent" :ret :i32 :args ((a :addr))
  "sceVoiceChatStartChannelEvent" :ret :i32 :args ((a :addr))
  "sceVoiceChatStartDaemonEvent" :ret :i32 :args ((a :addr))
  "sceVoiceChatStartMemberEvent" :ret :i32 :args ((a :addr))
  "sceVoiceChatStartRangedMemberEvent" :ret :i32 :args ((a :addr))
  "sceVoiceChatStartVoiceEvent" :ret :i32 :args ((a :addr))
  "sceVoiceChatStopAccessibilityEvent" :ret :i32 :args ((a :addr))
  "sceVoiceChatStopChannelEvent" :ret :i32 :args ((a :addr))
  "sceVoiceChatStopDaemonEvent" :ret :i32 :args ((a :addr))
  "sceVoiceChatStopMemberEvent" :ret :i32 :args ((a :addr))
  "sceVoiceChatStopRangedMemberEvent" :ret :i32 :args ((a :addr))
  "sceVoiceChatStopVoiceEvent" :ret :i32 :args ((a :addr))
  "sceVoiceChatTerminate" :ret :i32 :args ()
  "sceVoiceChatUnregisterAccessibilityEventHandler" :ret :i32 :args ((a :addr))
  "sceVoiceChatUnregisterChannelEventHandler" :ret :i32 :args ((a :addr))
  "sceVoiceChatUnregisterDaemonEventHandler" :ret :i32 :args ((a :addr))
  "sceVoiceChatUnregisterMemberEventHandler" :ret :i32 :args ((a :addr))
  "sceVoiceChatUnregisterMicEventHandler" :ret :i32 :args ((a :addr))
  "sceVoiceChatUnregisterMicEventHandler2" :ret :i32 :args ()
  "sceVoiceChatUnregisterPartyUserStateChangedHandler" :ret :i32 :args ((a :addr))
  "sceVoiceChatUnregisterRangedMemberEventHandler" :ret :i32 :args ((a :addr))
  "sceVoiceChatUnregisterVoiceEventHandler" :ret :i32 :args ((a :addr)))

(defhle-todo "libSceVoiceCommand"
  "sceVoiceCommandBindSubDictionary" :ret :i32 :args ()
  "sceVoiceCommandClearUndefinedKeywordGroup" :ret :i32 :args ()
  "sceVoiceCommandClearUndefinedSentence" :ret :i32 :args ()
  "sceVoiceCommandClosePort" :ret :i32 :args ()
  "sceVoiceCommandCreateMainDictionary" :ret :i32 :args ()
  "sceVoiceCommandGetKeywordGroupInfo" :ret :i32 :args ()
  "sceVoiceCommandGetKeywordLanguage" :ret :i32 :args ()
  "sceVoiceCommandGetKeywordParameter" :ret :i32 :args ()
  "sceVoiceCommandGetKeywordPortNum" :ret :i32 :args ()
  "sceVoiceCommandGetResultDetail" :ret :i32 :args ()
  "sceVoiceCommandGetSentenceInfo" :ret :i32 :args ()
  "sceVoiceCommandInit" :ret :i32 :args ()
  "sceVoiceCommandOpenMainDictionary" :ret :i32 :args ()
  "sceVoiceCommandOpenMainDictionary_internal" :ret :i32 :args ()
  "sceVoiceCommandProcess" :ret :i32 :args ()
  "sceVoiceCommandSetInputID" :ret :i32 :args ()
  "sceVoiceCommandSetKeywordParameter" :ret :i32 :args ()
  "sceVoiceCommandSetMuteSentence" :ret :i32 :args ()
  "sceVoiceCommandSetUndefinedKeywordGroup" :ret :i32 :args ()
  "sceVoiceCommandSetUndefinedSentence" :ret :i32 :args ()
  "sceVoiceCommandSetUnmuteSentence" :ret :i32 :args ()
  "sceVoiceCommandStartRecognize" :ret :i32 :args ()
  "sceVoiceCommandStopRecognize" :ret :i32 :args ())

(defhle-todo "libSceVoiceQoS"
  "sceVoiceQoSConnect" :ret :i32 :args ((connection-id :addr) (local-id :i32) (remote-id :i32))
  "sceVoiceQoSCreateLocalEndpoint" :ret :i32 :args ((local-id :addr) (user-id :i32) (device-in-id :i32) (device-out-id :i32))
  "sceVoiceQoSCreateRemoteEndpoint" :ret :i32 :args ((remote-id :addr))
  "sceVoiceQoSDebugGetStatus" :ret :i32 :args ((connection-id :i32) (status-id :i32) (value :addr) (size :i32))
  "sceVoiceQoSDeleteLocalEndpoint" :ret :i32 :args ((local-id :i32))
  "sceVoiceQoSDeleteRemoteEndpoint" :ret :i32 :args ((remote-id :i32))
  "sceVoiceQoSDisableChat" :ret :i32 :args ()
  "sceVoiceQoSDisconnect" :ret :i32 :args ((connection-id :i32))
  "sceVoiceQoSEnableChat" :ret :i32 :args ()
  "sceVoiceQoSEnd" :ret :i32 :args ()
  "sceVoiceQoSGetConnectionAttribute" :ret :i32 :args ((connection-id :i32) (attribute-id :i32) (value :addr) (size :i32))
  "sceVoiceQoSGetLocalEndpoint" :ret :i32 :args ((connection-id :i32) (local-id :addr))
  "sceVoiceQoSGetLocalEndpointAttribute" :ret :i32 :args ((local-id :i32) (attribute-id :i32) (value :addr) (size :i32))
  "sceVoiceQoSGetRemoteEndpoint" :ret :i32 :args ((connection-id :i32) (remote-id :addr))
  "sceVoiceQoSGetRemoteEndpointAttribute" :ret :i32 :args ((remote-id :i32) (attribute-id :i32) (value :addr) (size :i32))
  "sceVoiceQoSGetStatus" :ret :i32 :args ((connection-id :i32) (status-id :i32) (value :addr) (size :i32))
  "sceVoiceQoSInit" :ret :i32 :args ((mem-block :addr) (mem-size :u32) (app-type :i32))
  "sceVoiceQoSInitHQ" :ret :i32 :args ((memory :addr) (memory-size :u32) (app-type :i32))
  "sceVoiceQoSReadPacket" :ret :i32 :args ((connection-id :i32) (buffer :addr) (size :addr))
  "sceVoiceQoSSetConnectionAttribute" :ret :i32 :args ((connection-id :i32) (attribute-id :i32) (value :addr) (size :i32))
  "sceVoiceQoSSetLocalEndpointAttribute" :ret :i32 :args ((local-id :i32) (attribute-id :i32) (value :addr) (size :i32))
  "sceVoiceQoSSetMode" :ret :i32 :args ()
  "sceVoiceQoSSetRemoteEndpointAttribute" :ret :i32 :args ((remote-id :i32) (attribute-id :i32) (value :addr) (size :i32))
  "sceVoiceQoSTerminate" :ret :i32 :args ()
  "sceVoiceQoSWritePacket" :ret :i32 :args ((connection-id :i32) (buffer :addr) (size :addr)))

(defhle-todo "libSceVorbisDec"
  "sceVorbisDecBitrate" :ret :i64 :args ((vf :addr) (link :i32))
  "sceVorbisDecBitrateInstant" :ret :i64 :args ((vf :addr))
  "sceVorbisDecClear" :ret :i32 :args ((vf :addr))
  "sceVorbisDecComment" :ret :addr :args ((vf :addr) (link :i32))
  "sceVorbisDecCrossLap" :ret :i32 :args ((first :addr) (second :addr))
  "sceVorbisDecGetDecodePriority" :ret :i32 :args ()
  "sceVorbisDecGetLastDecodeError" :ret :i32 :args ()
  "sceVorbisDecHalfrate" :ret :i32 :args ((vf :addr) (flag :i32))
  "sceVorbisDecHalfrateP" :ret :i32 :args ((vf :addr))
  "sceVorbisDecInfo" :ret :addr :args ((vf :addr) (link :i32))
  "sceVorbisDecOpenCallbacks"
  "sceVorbisDecPcmSeek" :ret :i32 :args ((vf :addr) (position :i64))
  "sceVorbisDecPcmSeekLap" :ret :i32 :args ((vf :addr) (position :i64))
  "sceVorbisDecPcmSeekPage" :ret :i32 :args ((vf :addr) (position :i64))
  "sceVorbisDecPcmSeekPageLap" :ret :i32 :args ((vf :addr) (position :i64))
  "sceVorbisDecPcmTell" :ret :i64 :args ((vf :addr))
  "sceVorbisDecPcmTotal" :ret :i64 :args ((vf :addr) (link :i32))
  "sceVorbisDecRawSeek" :ret :i32 :args ((vf :addr) (position :i64))
  "sceVorbisDecRawSeekLap" :ret :i32 :args ((vf :addr) (position :i64))
  "sceVorbisDecRawTell" :ret :i64 :args ((vf :addr))
  "sceVorbisDecRawTotal" :ret :i64 :args ((vf :addr) (link :i32))
  "sceVorbisDecRead" :ret :i64 :args ((vf :addr) (buffer :addr) (length :i32) (big-endian :i32) (word :i32) (is-signed :i32) (bitstream :addr))
  "sceVorbisDecReadFilter" :ret :i64 :args ((vf :addr) (buffer :addr) (length :i32) (big-endian :i32) (word :i32) (is-signed :i32) (bitstream :addr) (filter :addr) (filter-param :addr))
  "sceVorbisDecReadFloat" :ret :i64 :args ((vf :addr) (pcm-channels :addr) (samples :i32) (bitstream :addr))
  "sceVorbisDecSeekable" :ret :i64 :args ((vf :addr))
  "sceVorbisDecSerialNumber" :ret :i64 :args ((vf :addr) (link :i32))
  "sceVorbisDecSetDecodePriority" :ret :i32 :args ()
  "sceVorbisDecStreams" :ret :i64 :args ((vf :addr))
  "sceVorbisDecTimeSeek" :ret :i32 :args ((vf :addr) (position :f64))
  "sceVorbisDecTimeSeekLap" :ret :i32 :args ((vf :addr) (position :f64))
  "sceVorbisDecTimeSeekPage" :ret :i32 :args ((vf :addr) (position :f64))
  "sceVorbisDecTimeSeekPageLap" :ret :i32 :args ((vf :addr) (position :f64))
  "sceVorbisDecTimeTell" :ret :f64 :args ((vf :addr))
  "sceVorbisDecTimeTotal" :ret :f64 :args ((vf :addr) (link :i32)))

(defhle-todo "libSceVrHand"
  "sceVrHandFinalize" :ret :i32 :args ()
  "sceVrHandGetMesh" :ret :i32 :args ()
  "sceVrHandGetMeshSize" :ret :i32 :args ((size :addr))
  "sceVrHandGetResult" :ret :i32 :args ()
  "sceVrHandInitialize" :ret :i32 :args ((param :addr))
  "sceVrHandQueryMemory" :ret :i32 :args ((param :addr) (result :addr))
  "sceVrHandStart" :ret :i32 :args ((param :addr))
  "sceVrHandStop" :ret :i32 :args ())

(defhle-todo "libSceVrServiceDialog"
  "sceVrServiceDialogClose" :ret :i32 :args ()
  "sceVrServiceDialogGetResult" :ret :i32 :args ((result :addr))
  "sceVrServiceDialogGetStatus" :ret :i32 :args ()
  "sceVrServiceDialogInitialize" :ret :i32 :args ()
  "sceVrServiceDialogOpen" :ret :i32 :args ((param :addr))
  "sceVrServiceDialogTerminate" :ret :i32 :args ()
  "sceVrServiceDialogUpdateStatus" :ret :i32 :args ())

(defhle-todo "libSceVrSetupDialog"
  "sceVrSetupDialogGetStatus" :ret :i32 :args ())

(defhle-todo "libSceVrTracker"
  "#5ucmy8hcSPk" :ret :i32 :args ()
  "#9kB+RsZt84M" :ret :i32 :args ()
  "#D6TJSfjTAk4" :ret :i32 :args ()
  "#ERmwvjmfN+c" :ret :i32 :args ()
  "#KFxq-AnEL34" :ret :i32 :args ()
  "#SSi0OBa8RA0" :ret :i32 :args ()
  "#hj7zLvyw+pw" :ret :i32 :args ()
  "#mmzbIQNmT4o" :ret :i32 :args ()
  "#tNJrfYsY3wY" :ret :i32 :args ()
  "sceVrTrackerCpuPopMarker" :ret :i32 :args ()
  "sceVrTrackerCpuProcess" :ret :i32 :args ((param :addr))
  "sceVrTrackerCpuPushMarker" :ret :i32 :args ()
  "sceVrTrackerGetLiveCaptureId" :ret :i32 :args ()
  "sceVrTrackerGetPlayAreaWarningInfo" :ret :i32 :args ((info :addr))
  "sceVrTrackerGetResult" :ret :i32 :args ((param :addr) (result :addr))
  "sceVrTrackerGetTime" :ret :i32 :args ((time :addr))
  "sceVrTrackerGpuSubmit" :ret :i32 :args ((param :addr))
  "sceVrTrackerGpuWait" :ret :i32 :args ((param :addr))
  "sceVrTrackerGpuWaitAndCpuProcess" :ret :i32 :args ()
  "sceVrTrackerInit" :ret :i32 :args ((param :addr))
  "sceVrTrackerNotifyEndOfCpuProcess" :ret :i32 :args ((param :addr))
  "sceVrTrackerQueryMemory" :ret :i32 :args ((param :addr) (result :addr))
  "sceVrTrackerRecalibrate" :ret :i32 :args ((param :addr))
  "sceVrTrackerRegisterDevice" :ret :i32 :args ((device-type :i32) (handle :i32))
  "sceVrTrackerRegisterDevice2" :ret :i32 :args ((device-type :i32) (handle :i32))
  "sceVrTrackerRegisterDeviceInternal" :ret :i32 :args ((device-type :i32) (handle :i32) (unk0 :i32) (a3 :i32))
  "sceVrTrackerResetAll" :ret :i32 :args ()
  "sceVrTrackerResetOrientationRelative" :ret :i32 :args ((device-type :i32) (handle :i32))
  "sceVrTrackerSaveInternalBuffers" :ret :i32 :args ()
  "sceVrTrackerSetDeviceRejection" :ret :i32 :args ()
  "sceVrTrackerSetDurationUntilStatusNotTracking" :ret :i32 :args ((device-type :i32) (a1 :u32))
  "sceVrTrackerSetExtendedMode" :ret :i32 :args ()
  "sceVrTrackerSetLEDBrightness" :ret :i32 :args ()
  "sceVrTrackerSetRestingMode" :ret :i32 :args ()
  "sceVrTrackerStartLiveCapture" :ret :i32 :args ()
  "sceVrTrackerStopLiveCapture" :ret :i32 :args ()
  "sceVrTrackerTerm" :ret :i32 :args ()
  "sceVrTrackerUnregisterDevice" :ret :i32 :args ((handle :i32))
  "sceVrTrackerUpdateMotionSensorData" :ret :i32 :args ((param :addr)))

(defhle-todo "libSceVrTracker2"
  "#4+B+TcHEHks"
  "#4l7x+uy3dWw"
  "#6r01IawmypA"
  "#73zcxAFawYk"
  "#80IxOn8swIA"
  "#940WPg+WwIk"
  "#9ATuhVfn9Dw"
  "#9BaFhspHF+E"
  "#9R6W33Au4B4"
  "#B2vw+s-0Dfo"
  "#BSwAdB3GM3o"
  "#BjVg0fKV9VA"
  "#DsOfryhbm4U"
  "#Ek4WMOvwv6g"
  "#H2Mnx7gz4ac"
  "#HAJB7irjl+0"
  "#IB0qcDVu8vU"
  "#JnSmj+5E8WY"
  "#LQV4nz6wteY"
  "#LrSc+KuxIkg"
  "#MHekhnRBKAw"
  "#O8ZkTFtvUL4"
  "#OYTKt9diFOY"
  "#OvKC351Udqo"
  "#QdHQnM0XICI"
  "#QyZvFyf-QEk"
  "#SgunslIO-C0"
  "#TIpYP35JzUs"
  "#U1VYczwqukY"
  "#UfUYgiT7VK0"
  "#Ur+M5wy+QBY"
  "#W1YAO6G+hNc"
  "#XknY0IDcOwU"
  "#Z0rfHOHQV1w"
  "#ZXlt-Xb3da4"
  "#ZsD1-thjXS4"
  "#ZwnIsDe1eNE"
  "#a1kWSTYGBxg"
  "#cCKExge5d3A"
  "#cjDz4kYJKTw"
  "#eGxBJ0IolOA"
  "#fTYZOZepkqE"
  "#gn6e5I4g9bw"
  "#jRmuXjsknsI"
  "#lb9q5nJ4vzk"
  "#loU5lT92Zrw"
  "#oDV5j-2Luic"
  "#oOLE62H66z0"
  "#oZDm1bynCaA"
  "#qnCmEbUGqWY"
  "#t+86o9sCZ-Y"
  "#vegrWFNiQwc"
  "#wjmVbmf58rE"
  "#wwbt4s8cbMQ"
  "#x0pGthEwf88"
  "#x2mN50nKScs"
  "#y79S3-zrJKg"
  "#zUwxBEKr3fc"
  "#zeof7sF2fqE"
  "SceVrTracker2DepthCubeMapGetData" :ret :i32 :args ((result :addr))
  "SceVrTracker2DepthCubeMapInit" :ret :i32 :args ((output :addr))
  "SceVrTracker2DepthCubeMapUpdate" :ret :i32 :args ((frame :addr))
  "VrTracker2Accept" :ret :i32 :args ()
  "VrTracker2AcquireCameraFrame" :ret :i32 :args ((selector :u32) (frame :addr))
  "VrTracker2AcquireCameraFrameWithMetadata" :ret :i32 :args ((selector :u32) (frame :addr) (metadata :addr))
  "VrTracker2ClearWideResult" :ret :i32 :args ((result :addr))
  "VrTracker2ClearWord" :ret :i32 :args ((output :addr))
  "VrTracker2FitBoundary" :ret :i32 :args ((boundary :addr) (result :addr))
  "VrTracker2FitBoundaryWithBounds" :ret :i32 :args ((boundary :addr) (first-bounds :addr) (second-bounds :addr) (result :addr))
  "VrTracker2GetCounter" :ret :i32 :args ((counter :addr) (selector :u32))
  "VrTracker2GetDeviceCalibrationStatus" :ret :i32 :args ((device-handle :i32) (status :addr))
  "VrTracker2GetDeviceDiagnostics" :ret :i32 :args ((diagnostics :addr))
  "VrTracker2GetDeviceState" :ret :i32 :args ((device-handle :i32) (state :addr))
  "VrTracker2GetDiagnosticResult" :ret :i32 :args ((result :addr))
  "VrTracker2GetDiagnosticState" :ret :i32 :args ((state :addr))
  "VrTracker2GetDiagnosticText" :ret :i32 :args ((text :addr))
  "VrTracker2GetExtendedDiagnosticState" :ret :i32 :args ((state :addr))
  "VrTracker2GetExtendedResult" :ret :i32 :args ((result :addr))
  "VrTracker2GetMapConfiguration" :ret :i32 :args ((configuration :addr))
  "VrTracker2GetMapData" :ret :i32 :args ((data :addr) (size :u32))
  "VrTracker2GetMapScalar" :ret :i32 :args ((value :addr) (data :addr))
  "VrTracker2GetMapStatus" :ret :i32 :args ((status :addr))
  "VrTracker2GetScalarOption" :ret :i32 :args ((value :addr))
  "VrTracker2GetSensorDiagnostics" :ret :i32 :args ((diagnostics :addr))
  "VrTracker2GetSensorSummary" :ret :i32 :args ((summary :addr))
  "VrTracker2GetTimedPose" :ret :i32 :args ((result :addr) (timestamp :u64) (user-tag :u64))
  "VrTracker2GetTimingDiagnostics" :ret :i32 :args ((diagnostics :addr))
  "VrTracker2GetTrackingFlags" :ret :i32 :args ((active :addr) (flags :addr))
  "VrTracker2NotInitialized" :ret :i32 :args ()
  "VrTracker2ReleaseCameraFrame" :ret :i32 :args ((frame :addr))
  "VrTracker2SetMapConfiguration" :ret :i32 :args ((configuration :addr))
  "VrTracker2SetScalarOption" :ret :i32 :args ((value :f32))
  "VrTracker2Unknown01" :ret :i32 :args ((result :addr) (capacity :u32))
  "VrTracker2Unknown03" :ret :i32 :args ((mode :u32) (output :addr) (capacity :usize) (written-size :addr))
  "VrTracker2Unknown04" :ret :i32 :args ((parameter :addr) (result :addr))
  "VrTracker2Unknown05" :ret :i32 :args ((pose :addr) (coordinate-id :u64))
  "VrTracker2Unknown06" :ret :i32 :args ((data :addr))
  "VrTracker2Unknown07" :ret :i32 :args ((parameter :addr) (result :addr))
  "VrTracker2UnsupportedCoordinateOperation" :ret :i32 :args ((parameter :addr))
  "sceVrTracker2ActivateMap" :ret :i32 :args ()
  "sceVrTracker2CheckDeviceIsInsidePlayAreaBoundary" :ret :i32 :args ((device-handle :i32) (result :addr))
  "sceVrTracker2CheckPointIsInsidePlayAreaBoundary" :ret :i32 :args ((position :addr) (result :addr))
  "sceVrTracker2Finalize" :ret :i32 :args ()
  "sceVrTracker2GetControllerConfig" :ret :i32 :args ((configuration :addr))
  "sceVrTracker2GetControllerImage" :ret :i32 :args ((images :addr))
  "sceVrTracker2GetControllerTraceResult" :ret :i32 :args ()
  "sceVrTracker2GetCoordinateSystem" :ret :i32 :args ((coordinate-system :addr))
  "sceVrTracker2GetCoordinateSystemEx" :ret :i32 :args ((coordinate-system :addr))
  "sceVrTracker2GetCurrentPlayAreaId" :ret :i32 :args ((device-handle :i32) (state :addr))
  "sceVrTracker2GetHeadPosFromEye" :ret :i32 :args ((device-handle :i32) (result :addr))
  "sceVrTracker2GetIrTrackerResult" :ret :i32 :args ((frame :addr))
  "sceVrTracker2GetMapQuality" :ret :i32 :args ((first :addr) (second :addr))
  "sceVrTracker2GetNearObjectDepth" :ret :i32 :args ((value :addr))
  "sceVrTracker2GetPlayAreaConfig" :ret :i32 :args ((result :addr))
  "sceVrTracker2GetPlayAreaData" :ret :i32 :args ((parameter :addr))
  "sceVrTracker2GetPlayAreaData2" :ret :i32 :args ((device-handle :i32) (selector :i32) (parameter :addr))
  "sceVrTracker2GetPlayAreaInformation" :ret :i32 :args ((status :addr))
  "sceVrTracker2GetPlayAreaOrientedBoundingBox" :ret :i32 :args ((box :addr))
  "sceVrTracker2GetPlayAreaOrientedBoundingBoxEx" :ret :i32 :args ((bounds :addr))
  "sceVrTracker2GetPlayAreaResult" :ret :i32 :args ((status :addr))
  "sceVrTracker2GetRawCameraMesh" :ret :i32 :args ((vertices :addr) (indices :addr) (format :u32))
  "sceVrTracker2GetRawCameraMeshSize" :ret :i32 :args ((requirement :addr) (format :u32))
  "sceVrTracker2GetRelocalizerConfig" :ret :i32 :args ((parameter :addr))
  "sceVrTracker2GetRelocalizerResult" :ret :i32 :args ((result :addr))
  "sceVrTracker2GetResultForPlayArea" :ret :i32 :args ((parameter :addr) (result :addr))
  "sceVrTracker2GetResultForPlayAreaEx" :ret :i32 :args ((parameter :addr) (result :addr))
  "sceVrTracker2GetSlamConfig" :ret :i32 :args ((result :addr))
  "sceVrTracker2GetSlamResult" :ret :i32 :args ((parameter :addr) (result :addr))
  "sceVrTracker2InitializeMap" :ret :i32 :args ((device-handle :i32) (parameter :addr))
  "sceVrTracker2IrGetDebugRawImage" :ret :i32 :args ((image :addr) (size :u32) (frame-id :addr))
  "sceVrTracker2LocateCoordinateSystem" :ret :i32 :args ((coordinate-system :u32) (location :addr))
  "sceVrTracker2LocateCoordinateSystemEx" :ret :i32 :args ((first-coordinate-system :u32) (second-coordinate-system :u32) (result :addr))
  "sceVrTracker2RefineMap" :ret :i32 :args ()
  "sceVrTracker2RemoveMap" :ret :i32 :args ()
  "sceVrTracker2ResetLocalCoordinate" :ret :i32 :args ((device-handle :i32))
  "sceVrTracker2ResetLocalCoordinateEx" :ret :i32 :args ((device-handle :i32))
  "sceVrTracker2ResetLocalCoordinateWithPose" :ret :i32 :args ((parameter :addr))
  "sceVrTracker2SetControllerConfig" :ret :i32 :args ((configuration :addr))
  "sceVrTracker2SetCoordinateSystemEx" :ret :i32 :args ((coordinate-system :u32))
  "sceVrTracker2SetCurrentPlayAreaId" :ret :i32 :args ((device-handle :i32) (selector :i32))
  "sceVrTracker2SetPlayAreaConfig" :ret :i32 :args ((parameter :addr))
  "sceVrTracker2SetPlayAreaData" :ret :i32 :args ((parameter :addr))
  "sceVrTracker2SetPlayAreaData2" :ret :i32 :args ((device-handle :i32) (selector :i32) (parameter :addr))
  "sceVrTracker2SetRelocalizerConfig" :ret :i32 :args ((parameter :addr))
  "sceVrTracker2SetSlamConfig" :ret :i32 :args ((options :addr))
  "sceVrTracker2UnregisterDevice" :ret :i32 :args ((device-handle :i32)))

(defhle-todo "libSceWebBrowserDialog"
  "#8r4EJ3FiX4w" :ret :i32 :args ((param :addr))
  "sceWebBrowserDialogGetEvent" :ret :i32 :args ((event :addr))
  "sceWebBrowserDialogNavigate" :ret :i32 :args ((param :addr))
  "sceWebBrowserDialogSetZoom" :ret :i32 :args ((param :addr)))

(defhle-todo "libSceZlib"
  "sceZlibFinalize" :ret :i32 :args ()
  "sceZlibGetResult" :ret :i32 :args ((request-id :u64) (destination-length :addr) (status :addr))
  "sceZlibInflate" :ret :i32 :args ((source :addr) (source-length :u32) (destination :addr) (destination-length :u32) (request-id :addr))
  "sceZlibInitialize" :ret :i32 :args ((buffer :addr) (length :u64))
  "sceZlibWaitForDone" :ret :i32 :args ((request-id :addr) (timeout :addr)))
