;;;; audioapplet.lisp - nn::audio's applet-manager sound control, fade events, and DSP usage queries.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/nn/audio.c and audio.hook ([SCARLETNX]). *(UNVERIFIED)*
;;;;
;;;; Implements all nn-audio-applet hooks (including the six RequestResume*/RequestSuspend*
;;;; forms taking a SystemEventType* via hook-attach-event, signaled immediately as fade completes).

(in-package :sys.horizon.nn)

(defconstant +audio-applet-volume-one+ #x3F800000) ; 1.0f

(defhook nnaudio-get-dsp-usage "_ZN2nn5audio11GetDspUsageEv"
  :family nn-audio-applet :ret :u32 :args ()
  0)

(defhook nnaudio-get-dsp-statistics "_ZN2nn5audio16GetDspStatisticsEPNS0_13DspStatisticsE"
  :family nn-audio-applet :ret :u32 :args ((statistics :addr))
  (declare (ignore statistics))
  0)

(defhook nnaudio-applet-fade "_ZN2nn5audio18RequestResumeAudioENS_6applet20AppletResourceUserIdENS_8TimeSpanE"
  :family nn-audio-applet :ret :u32 :args ((user :u64) (fade :i64))
  (declare (ignore user fade))
  0)

(defhook nnaudio-applet-fade "_ZN2nn5audio19RequestSuspendAudioENS_6applet20AppletResourceUserIdENS_8TimeSpanE"
  :family nn-audio-applet :ret :u32 :args ((user :u64) (fade :i64)))

(defhook nnaudio-applet-fade "_ZN2nn5audio21RequestResumeAudioInsENS_6applet20AppletResourceUserIdENS_8TimeSpanE"
  :family nn-audio-applet :ret :u32 :args ((user :u64) (fade :i64)))

(defhook nnaudio-applet-fade "_ZN2nn5audio22RequestResumeAudioOutsENS_6applet20AppletResourceUserIdENS_8TimeSpanE"
  :family nn-audio-applet :ret :u32 :args ((user :u64) (fade :i64)))

(defhook nnaudio-applet-fade "_ZN2nn5audio22RequestSuspendAudioInsENS_6applet20AppletResourceUserIdENS_8TimeSpanE"
  :family nn-audio-applet :ret :u32 :args ((user :u64) (fade :i64)))

(defhook nnaudio-applet-fade "_ZN2nn5audio23RequestSuspendAudioOutsENS_6applet20AppletResourceUserIdENS_8TimeSpanE"
  :family nn-audio-applet :ret :u32 :args ((user :u64) (fade :i64)))

(defhook nnaudio-applet-fade "_ZN2nn5audio27RequestResumeAudioRenderersENS_6applet20AppletResourceUserIdENS_8TimeSpanE"
  :family nn-audio-applet :ret :u32 :args ((user :u64) (fade :i64)))

(defhook nnaudio-applet-fade "_ZN2nn5audio28RequestSuspendAudioRenderersENS_6applet20AppletResourceUserIdENS_8TimeSpanE"
  :family nn-audio-applet :ret :u32 :args ((user :u64) (fade :i64)))

(defhook nnaudio-get-applet-state-summaries "_ZN2nn5audio23GetAppletStateSummariesEPNS0_18AppletStateSummaryEi"
  :family nn-audio-applet :ret :i32 :args ((summaries :addr) (count :i32))
  (declare (ignore summaries count))
  0)

(defhook nnaudio-set-dsp-usage-measurement "_ZN2nn5audio25EnableDspUsageMeasurementEv"
  :family nn-audio-applet :ret :void :args ()
  nil)

(defhook nnaudio-set-dsp-usage-measurement "_ZN2nn5audio26DisableDspUsageMeasurementEv"
  :family nn-audio-applet :ret :void :args ())

(defhook nnaudio-applet-user "_ZN2nn5audio26RequestResumeAudioForDebugENS_6applet20AppletResourceUserIdE"
  :family nn-audio-applet :ret :u32 :args ((user :u64))
  (declare (ignore user))
  0)

(defhook nnaudio-applet-user "_ZN2nn5audio27RequestSuspendAudioForDebugENS_6applet20AppletResourceUserIdE"
  :family nn-audio-applet :ret :u32 :args ((user :u64)))

(defhook nnaudio-applet-user "_ZN2nn5audio28RegisterAppletResourceUserIdENS_6applet20AppletResourceUserIdE"
  :family nn-audio-applet :ret :u32 :args ((user :u64)))

(defhook nnaudio-applet-user "_ZN2nn5audio29RequestResumeAudioInsForDebugENS_6applet20AppletResourceUserIdE"
  :family nn-audio-applet :ret :u32 :args ((user :u64)))

(defhook nnaudio-applet-user "_ZN2nn5audio30RequestResumeAudioOutsForDebugENS_6applet20AppletResourceUserIdE"
  :family nn-audio-applet :ret :u32 :args ((user :u64)))

(defhook nnaudio-applet-user "_ZN2nn5audio30RequestSuspendAudioInsForDebugENS_6applet20AppletResourceUserIdE"
  :family nn-audio-applet :ret :u32 :args ((user :u64)))

(defhook nnaudio-applet-user "_ZN2nn5audio30UnregisterAppletResourceUserIdENS_6applet20AppletResourceUserIdE"
  :family nn-audio-applet :ret :u32 :args ((user :u64)))

(defhook nnaudio-applet-user "_ZN2nn5audio31RequestSuspendAudioOutsForDebugENS_6applet20AppletResourceUserIdE"
  :family nn-audio-applet :ret :u32 :args ((user :u64)))

(defhook nnaudio-applet-user "_ZN2nn5audio35RequestResumeAudioRenderersForDebugENS_6applet20AppletResourceUserIdE"
  :family nn-audio-applet :ret :u32 :args ((user :u64)))

(defhook nnaudio-applet-user "_ZN2nn5audio36RequestSuspendAudioRenderersForDebugENS_6applet20AppletResourceUserIdE"
  :family nn-audio-applet :ret :u32 :args ((user :u64)))

(defhook nnaudio-applet-get-volume "_ZN2nn5audio30GetAudioInsProcessMasterVolumeEPfNS_6applet20AppletResourceUserIdE"
  :family nn-audio-applet :ret :u32 :args ((volume :addr) (user :u64))
  (declare (ignore user))
  (when (/= volume 0) (ww32 volume +audio-applet-volume-one+))
  0)

(defhook nnaudio-applet-get-volume "_ZN2nn5audio31GetAudioOutsProcessMasterVolumeEPfNS_6applet20AppletResourceUserIdE"
  :family nn-audio-applet :ret :u32 :args ((volume :addr) (user :u64)))

(defhook nnaudio-applet-get-volume "_ZN2nn5audio31GetAudioOutsProcessRecordVolumeEPfNS_6applet20AppletResourceUserIdE"
  :family nn-audio-applet :ret :u32 :args ((volume :addr) (user :u64)))

(defhook nnaudio-applet-get-volume "_ZN2nn5audio32GetAudioInputProcessMasterVolumeEPfNS_6applet20AppletResourceUserIdE"
  :family nn-audio-applet :ret :u32 :args ((volume :addr) (user :u64)))

(defhook nnaudio-applet-get-volume "_ZN2nn5audio33GetAudioOutputProcessMasterVolumeEPfNS_6applet20AppletResourceUserIdE"
  :family nn-audio-applet :ret :u32 :args ((volume :addr) (user :u64)))

(defhook nnaudio-applet-get-volume "_ZN2nn5audio33GetAudioOutputProcessRecordVolumeEPfNS_6applet20AppletResourceUserIdE"
  :family nn-audio-applet :ret :u32 :args ((volume :addr) (user :u64)))

(defhook nnaudio-applet-get-volume "_ZN2nn5audio36GetAudioRenderersProcessMasterVolumeEPfNS_6applet20AppletResourceUserIdE"
  :family nn-audio-applet :ret :u32 :args ((volume :addr) (user :u64)))

(defhook nnaudio-applet-get-volume "_ZN2nn5audio36GetAudioRenderersProcessRecordVolumeEPfNS_6applet20AppletResourceUserIdE"
  :family nn-audio-applet :ret :u32 :args ((volume :addr) (user :u64)))

(defhook nnaudio-applet-set-volume "_ZN2nn5audio30SetAudioInsProcessMasterVolumeENS_6applet20AppletResourceUserIdEfNS_8TimeSpanE"
  :family nn-audio-applet :ret :u32 :args ((user :u64) (volume :f32) (fade :i64))
  (declare (ignore user volume fade))
  0)

(defhook nnaudio-applet-set-volume "_ZN2nn5audio31SetAudioOutsProcessMasterVolumeENS_6applet20AppletResourceUserIdEfNS_8TimeSpanE"
  :family nn-audio-applet :ret :u32 :args ((user :u64) (volume :f32) (fade :i64)))

(defhook nnaudio-applet-set-volume "_ZN2nn5audio31SetAudioOutsProcessRecordVolumeENS_6applet20AppletResourceUserIdEfNS_8TimeSpanE"
  :family nn-audio-applet :ret :u32 :args ((user :u64) (volume :f32) (fade :i64)))

(defhook nnaudio-applet-set-volume "_ZN2nn5audio32SetAudioInputProcessMasterVolumeENS_6applet20AppletResourceUserIdEfNS_8TimeSpanE"
  :family nn-audio-applet :ret :u32 :args ((user :u64) (volume :f32) (fade :i64)))

(defhook nnaudio-applet-set-volume "_ZN2nn5audio33SetAudioOutputProcessMasterVolumeENS_6applet20AppletResourceUserIdEfNS_8TimeSpanE"
  :family nn-audio-applet :ret :u32 :args ((user :u64) (volume :f32) (fade :i64)))

(defhook nnaudio-applet-set-volume "_ZN2nn5audio33SetAudioOutputProcessRecordVolumeENS_6applet20AppletResourceUserIdEfNS_8TimeSpanE"
  :family nn-audio-applet :ret :u32 :args ((user :u64) (volume :f32) (fade :i64)))

(defhook nnaudio-applet-set-volume "_ZN2nn5audio36SetAudioRenderersProcessMasterVolumeENS_6applet20AppletResourceUserIdEfNS_8TimeSpanE"
  :family nn-audio-applet :ret :u32 :args ((user :u64) (volume :f32) (fade :i64)))

(defhook nnaudio-applet-set-volume "_ZN2nn5audio36SetAudioRenderersProcessRecordVolumeENS_6applet20AppletResourceUserIdEfNS_8TimeSpanE"
  :family nn-audio-applet :ret :u32 :args ((user :u64) (volume :f32) (fade :i64)))

(defhook nnaudio-applet-fade-event "_ZN2nn5audio21RequestResumeAudioInsENS_6applet20AppletResourceUserIdENS_8TimeSpanEPNS_2os15SystemEventTypeE"
  :family nn-audio-applet :ret :u32 :args ((user :u64) (fade :i64) (event :addr))
  (declare (ignore user fade))
  (when (/= event 0)
    (let ((e (hook-attach-event event)))
      (declare (type (unsigned-byte 32) e))
      (when (/= e event-max)
        (event-signal e)
        (event-unref e))))
  0)

(defhook nnaudio-applet-fade-event "_ZN2nn5audio22RequestResumeAudioOutsENS_6applet20AppletResourceUserIdENS_8TimeSpanEPNS_2os15SystemEventTypeE"
  :family nn-audio-applet :ret :u32 :args ((user :u64) (fade :i64) (event :addr)))

(defhook nnaudio-applet-fade-event "_ZN2nn5audio22RequestSuspendAudioInsENS_6applet20AppletResourceUserIdENS_8TimeSpanEPNS_2os15SystemEventTypeE"
  :family nn-audio-applet :ret :u32 :args ((user :u64) (fade :i64) (event :addr)))

(defhook nnaudio-applet-fade-event "_ZN2nn5audio23RequestSuspendAudioOutsENS_6applet20AppletResourceUserIdENS_8TimeSpanEPNS_2os15SystemEventTypeE"
  :family nn-audio-applet :ret :u32 :args ((user :u64) (fade :i64) (event :addr)))

(defhook nnaudio-applet-fade-event "_ZN2nn5audio27RequestResumeAudioRenderersENS_6applet20AppletResourceUserIdENS_8TimeSpanEPNS_2os15SystemEventTypeE"
  :family nn-audio-applet :ret :u32 :args ((user :u64) (fade :i64) (event :addr)))

(defhook nnaudio-applet-fade-event "_ZN2nn5audio28RequestSuspendAudioRenderersENS_6applet20AppletResourceUserIdENS_8TimeSpanEPNS_2os15SystemEventTypeE"
  :family nn-audio-applet :ret :u32 :args ((user :u64) (fade :i64) (event :addr)))
