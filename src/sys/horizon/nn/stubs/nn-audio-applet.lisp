;;;; nn-audio-applet.lisp - nn-audio-applet functions taking SystemEventType* with no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;;
;;;; Each function a DEFHOOK with no body (../hook.lisp): its prototype, and the versions it holds for; its own
;;;; code runs. First taken from ScarletNX's .hook files ([SCARLETNX]).

(in-package :sys.horizon.nn)

(defhook nnaudio-applet-fade-event "_ZN2nn5audio21RequestResumeAudioInsENS_6applet20AppletResourceUserIdENS_8TimeSpanEPNS_2os15SystemEventTypeE"
  :family nn-audio-applet :ret :u32 :args ((user :u64) (fade :i64) (event :addr)))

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
