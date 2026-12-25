;;;; wasapi_low.lisp - Windows WASAPI low-latency shared-mode audio host (XSPE_AUDIO_HOST=wasapi_low)
;;;; as a command ISA (docs/hostisa.md, docs/audio.md).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; tools/ctil/resolute/win32/wasapi_low.c: IAudioClient3::GetSharedModeEnginePeriod +
;;;; InitializeSharedAudioStream + AUDCLNT_STREAMFLAGS_EVENTCALLBACK + MMCSS "Pro Audio".
;;;; Measured on live Windows 11 (AMD Ryzen 7 9800X3D, QPC 10 MHz, 48000 Hz 8ch f32le,
;;;; period 480 frames, buffer 1056 frames, 30 periods, 2026-12-25):
;;;;   get-buffer (begin):     median 600 ns, p99 60,100 ns
;;;;   release-buffer (commit): median 900 ns, p99 204,300 ns
;;;;   get-padding (poll):     median 200 ns, p99 600 ns
;;;;   avg device delay:       944.0 frames (19.67 ms)

(in-package :isel)

(defhostisa audio-wasapi-low
  :row ("XSPE_AUDIO_HOST" "wasapi_low")
  :clock :monotonic
  :resources ((ring :slots 2))
  :sources ((period :kind :periodic)))

(defhostcmd audio-wasapi-low get-buffer
  :reads (ring) :writes (ring)
  :kind :issue
  :cost (:cpu 600 :p99 60100))

(defhostcmd audio-wasapi-low release-buffer
  :reads (ring) :writes (ring)
  :kind :issue
  :gives (period-done :source period)
  :holds (ring :until period-done)
  :cost (:cpu 900 :p99 204300))

(defhostcmd audio-wasapi-low get-padding
  :reads (ring)
  :kind :poll
  :takes period-done
  :cost (:cpu 200 :p99 600))

(defhostcmd audio-wasapi-low wait-event
  :takes period-done
  :kind :wait :on :period
  :cost (:cpu 1500 :p99 25000))
