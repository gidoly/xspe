;;;; waveout.lisp - Windows Multimedia waveOut audio host (XSPE_AUDIO_HOST=waveout)
;;;; as a command ISA (docs/hostisa.md, docs/audio.md).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; tools/ctil/resolute/win32/waveout.c: winmm waveOutOpen(CALLBACK_EVENT) + waveOutPrepareHeader +
;;;; waveOutWrite + waveOutGetPosition; minimal legacy floor for XSPE_PLATFORM=win32 and desktop Windows.
;;;; Measured on live Windows 11 (AMD Ryzen 7 9800X3D, QPC 10 MHz, 48000 Hz 2ch s16le,
;;;; ring 4x256 frames, 57 periods, 2026-12-25):
;;;;   reap-hdr (begin):       median 100 ns, p99 300 ns
;;;;   wave-out-write (commit): median 62,200 ns, p99 360,700 ns
;;;;   get-position (poll):    median 82,000 ns
;;;;   avg device delay:       628.8 frames (13.10 ms)

(in-package :isel)

(defhostisa audio-waveout
  :row ("XSPE_AUDIO_HOST" "waveout")
  :clock :monotonic
  :resources ((ring :slots 4))
  :sources ((period :kind :periodic)))

(defhostcmd audio-waveout reap-hdr
  :reads (ring) :writes (ring)
  :kind :issue
  :cost (:cpu 100 :p99 300))

(defhostcmd audio-waveout wave-out-write
  :reads (ring) :writes (ring)
  :kind :issue
  :gives (hdr-done :source period)
  :holds (ring :until hdr-done)
  :cost (:cpu 62200 :p99 360700))

(defhostcmd audio-waveout get-position
  :reads (ring)
  :kind :poll
  :takes hdr-done
  :cost (:cpu 82000 :p99 360000))

(defhostcmd audio-waveout wait-event
  :takes hdr-done
  :kind :wait :on :period
  :cost (:cpu 2500 :p99 40000))
