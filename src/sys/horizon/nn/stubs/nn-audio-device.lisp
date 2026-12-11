;;;; nn-audio-device.lisp - nn-audio-device notification functions taking SystemEvent* with no body here yet.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;;
;;;; Each function a DEFHOOK with no body (../hook.lisp): its prototype, and the versions it holds for; its own
;;;; code runs. First taken from ScarletNX's .hook files ([SCARLETNX]).

(in-package :sys.horizon.nn)

(defhook nnaudio-acquire-device-notification "_ZN2nn5audio35AcquireAudioInputDeviceNotificationEPNS_2os11SystemEventE"
  :family nn-audio-device :ret :void :args ((event :addr)))

(defhook nnaudio-acquire-device-notification "_ZN2nn5audio36AcquireAudioOutputDeviceNotificationEPNS_2os11SystemEventE"
  :family nn-audio-device :ret :void :args ((event :addr)))

(defhook nnaudio-release-device-notification "_ZN2nn5audio35ReleaseAudioInputDeviceNotificationEPNS_2os11SystemEventE"
  :family nn-audio-device :ret :void :args ((event :addr)))

(defhook nnaudio-release-device-notification "_ZN2nn5audio36ReleaseAudioOutputDeviceNotificationEPNS_2os11SystemEventE"
  :family nn-audio-device :ret :void :args ((event :addr)))

(defhook nnaudio-acquire-device-switch-event "_ZN2nn5audio36AcquireAudioDeviceSwitchNotificationEPNS_2os11SystemEventE"
  :family nn-audio-device :ret :void :args ((event :addr))
  :a32 1)

(defhook nnaudio-acquire-device-input-event "_ZN2nn5audio38AcquireAudioDeviceNotificationForInputEPNS_2os11SystemEventE"
  :family nn-audio-device :ret :void :args ((event :addr))
  :a32 1)

(defhook nnaudio-acquire-device-output-event "_ZN2nn5audio39AcquireAudioDeviceNotificationForOutputEPNS_2os11SystemEventE"
  :family nn-audio-device :ret :void :args ((event :addr))
  :a32 1)
