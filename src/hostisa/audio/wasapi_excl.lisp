;;;; wasapi_excl.lisp - Windows WASAPI exclusive event-driven audio host (XSPE_AUDIO_HOST=wasapi_excl)
;;;; as a command ISA (docs/hostisa.md, docs/audio.md).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; tools/ctil/resolute/win32/wasapi_excl.c: AUDCLNT_SHAREMODE_EXCLUSIVE +
;;;; AUDCLNT_STREAMFLAGS_EVENTCALLBACK + MMCSS "Pro Audio", bypassing the Windows Audio Engine mixer.
;;;; Measured on live Windows 11 (AMD Ryzen 7 9800X3D, QPC 10 MHz, 48000 Hz 2ch s16le,
;;;; exclusive DMA period 144 frames = 3.0 ms, 2x double-buffered = 288 frames, 100 periods, 2026-12-25):
;;;;   get-buffer (begin):     median 5,900 ns, p99 25,400 ns
;;;;   release-buffer (commit): median 1,900 ns (steady-state; initial Start transition 65.4 ms)
;;;;   get-position (poll):    median 11,800 ns, p99 54,600 ns
;;;;   avg device delay:       149.8 frames (3.12 ms)

(in-package :isel)

(defhostisa audio-wasapi-excl
  :row ("XSPE_AUDIO_HOST" "wasapi_excl")
  :clock :monotonic
  :resources ((dma :slots 2))
  :sources ((period :kind :periodic)))

(defhostcmd audio-wasapi-excl get-buffer
  :reads (dma) :writes (dma)
  :kind :issue
  :cost (:cpu 5900 :p99 25400))

(defhostcmd audio-wasapi-excl release-buffer
  :reads (dma) :writes (dma)
  :kind :issue
  :gives (dma-done :source period)
  :holds (dma :until dma-done)
  :cost (:cpu 1900 :p99 25000))

(defhostcmd audio-wasapi-excl get-position
  :reads (dma)
  :kind :poll
  :takes dma-done
  :cost (:cpu 11800 :p99 54600))

(defhostcmd audio-wasapi-excl wait-event
  :takes dma-done
  :kind :wait :on :period
  :cost (:cpu 2000 :p99 30000))
