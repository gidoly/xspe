;;;; audiodev.lisp - nn::audio's audio device queries, volume/auto-tune state, and device notifications.
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;; Copyright 2026 the ScarletNX contributors
;;;; After ScarletNX's src/nx/nn/audio.c and audio.hook ([SCARLETNX]). *(UNVERIFIED)*
;;;;
;;;; Implements all nn-audio-device hooks (including Acquire*/Release*Notification taking
;;;; SystemEvent* via hook-attach-event and hook-destroy-event).

(in-package :sys.horizon.nn)

(defconstant +audio-device-name-size+ #x100)
(defconstant +audio-device-volume-one+ #x3F800000) ; 1.0f

(declaim (type (unsigned-byte 32) *nn-audio-device-volume*)
         (type (unsigned-byte 8) *nn-audio-auto-tune*))
(defparameter *nn-audio-device-volume* +audio-device-volume-one+)
(defparameter *nn-audio-auto-tune* 0)

(defun audiodev-reset ()
  (setq *nn-audio-device-volume* +audio-device-volume-one+ *nn-audio-auto-tune* 0)
  nil)

(defmacro audio-bytes-at-p (a text)
  (let ((g (gensym "A")))
    `(let ((,g ,a))
       (declare (type (unsigned-byte 64) ,g))
       (and ,@(loop for c across text for i from 0 collect `(= (wr8 (+ ,g ,i)) ,(char-code c)))))))

(defun audio-tv-output-p (a)
  "T when A holds NUL-terminated \"AudioTvOutput\""
  (declare (type (unsigned-byte 64) a))
  (and (/= a 0) (audio-bytes-at-p a "AudioTvOutput") (= (wr8 (+ a 13)) 0)))

(defun audio-put-tv-output (a)
  (declare (type (unsigned-byte 64) a))
  (dotimes (i +audio-device-name-size+) (ww8 (+ a i) 0))
  (audio-put-name a "AudioTvOutput"))

(defhook nnaudio-list-device-names "_ZN2nn5audio19ListAudioDeviceNameEPNS0_15AudioDeviceNameEi"
  :family nn-audio-device :ret :i32 :args ((names :addr) (count :i32))
  :a32 1
  (if (or (= names 0) (< count 1))
      0
      (progn (audio-put-tv-output names) 1)))

(defhook nnaudio-list-device-names "_ZN2nn5audio25ListAudioOutputDeviceNameEPNS0_15AudioDeviceNameEi"
  :family nn-audio-device :ret :i32 :args ((names :addr) (count :i32)))

(defhook nnaudio-get-active-device-channel-count "_ZN2nn5audio21GetActiveChannelCountEv"
  :family nn-audio-device :ret :i32 :args ()
  :a32 1
  2)

(defhook nnaudio-get-active-device-channel-count "_ZN2nn5audio41GetActiveAudioDeviceChannelCountForOutputEv"
  :family nn-audio-device :ret :i32 :args ()
  :a32 1)

(defhook nnaudio-get-active-device-name "_ZN2nn5audio24GetActiveAudioDeviceNameEPNS0_15AudioDeviceNameE"
  :family nn-audio-device :ret :void :args ((name :addr))
  :a32 1
  (when (/= name 0) (audio-put-tv-output name))
  nil)

(defhook nnaudio-get-active-device-name "_ZN2nn5audio30GetActiveAudioOutputDeviceNameEPNS0_15AudioDeviceNameE"
  :family nn-audio-device :ret :void :args ((name :addr)))

(defhook nnaudio-get-device-output-volume "_ZN2nn5audio26GetAudioDeviceOutputVolumeEPKNS0_15AudioDeviceNameE"
  :family nn-audio-device :ret :f32 :args ((name :addr))
  :a32 1
  (if (audio-tv-output-p name) *nn-audio-device-volume* +audio-device-volume-one+))

(defhook nnaudio-set-device-output-volume "_ZN2nn5audio26SetAudioDeviceOutputVolumeEPKNS0_15AudioDeviceNameEf"
  :family nn-audio-device :ret :void :args ((name :addr) (volume :f32))
  :a32 1
  (when (audio-tv-output-p name)
    (setq *nn-audio-device-volume* volume))
  nil)

(defhook nnaudio-is-device-auto-tune "_ZN2nn5audio39IsDeviceOutputVolumeAutoTuneModeEnabledEv"
  :family nn-audio-device :ret :bool :args ()
  *nn-audio-auto-tune*)

(defhook nnaudio-set-device-auto-tune "_ZN2nn5audio40SetDeviceOutputVolumeAutoTuneModeEnabledEb"
  :family nn-audio-device :ret :void :args ((enabled :bool))
  (setq *nn-audio-auto-tune* (if (/= enabled 0) 1 0))
  nil)

(defun audiodev-attach (event signaled)
  "attach a kernel event to guest SystemEvent EVENT (signaled when SIGNALED /= 0) (UNVERIFIED)"
  (declare (type (unsigned-byte 64) event) (type (unsigned-byte 8) signaled))
  (when (/= event 0)
    (let ((e (hook-attach-event event)))
      (declare (type (unsigned-byte 32) e))
      (when (/= e event-max)
        (when (/= signaled 0) (event-signal e))
        (event-unref e))))
  nil)

(defhook nnaudio-acquire-device-notification "_ZN2nn5audio35AcquireAudioInputDeviceNotificationEPNS_2os11SystemEventE"
  :family nn-audio-device :ret :void :args ((event :addr))
  (audiodev-attach event 0))

(defhook nnaudio-acquire-device-notification "_ZN2nn5audio36AcquireAudioOutputDeviceNotificationEPNS_2os11SystemEventE"
  :family nn-audio-device :ret :void :args ((event :addr)))

(defhook nnaudio-release-device-notification "_ZN2nn5audio35ReleaseAudioInputDeviceNotificationEPNS_2os11SystemEventE"
  :family nn-audio-device :ret :void :args ((event :addr))
  (hook-destroy-event event)
  nil)

(defhook nnaudio-release-device-notification "_ZN2nn5audio36ReleaseAudioOutputDeviceNotificationEPNS_2os11SystemEventE"
  :family nn-audio-device :ret :void :args ((event :addr)))

(defhook nnaudio-acquire-device-switch-event "_ZN2nn5audio36AcquireAudioDeviceSwitchNotificationEPNS_2os11SystemEventE"
  :family nn-audio-device :ret :void :args ((event :addr))
  :a32 1
  (audiodev-attach event 1))

(defhook nnaudio-acquire-device-input-event "_ZN2nn5audio38AcquireAudioDeviceNotificationForInputEPNS_2os11SystemEventE"
  :family nn-audio-device :ret :void :args ((event :addr))
  :a32 1
  (audiodev-attach event 1))

(defhook nnaudio-acquire-device-output-event "_ZN2nn5audio39AcquireAudioDeviceNotificationForOutputEPNS_2os11SystemEventE"
  :family nn-audio-device :ret :void :args ((event :addr))
  :a32 1
  (audiodev-attach event 1))
