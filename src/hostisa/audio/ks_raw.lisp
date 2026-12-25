;;;; ks_raw.lisp - Windows WDM Kernel Streaming raw audio host (XSPE_AUDIO_HOST=ks_raw)
;;;; as a command ISA (docs/hostisa.md, docs/audio.md).
;;;; SPDX-License-Identifier: GPL-3.0-or-later
;;;;
;;;; tools/ctil/resolute/win32/ks_raw.c: SetupDi KSCATEGORY_RENDER + IOCTL_KS_PROPERTY +
;;;; KsCreatePin + overlapped IOCTL_KS_WRITE_STREAM direct kernel audio filter pin ring.
;;;; Measured on live Windows 11 (AMD Ryzen 7 9800X3D, QPC 10 MHz, 48000 Hz 2ch s16le,
;;;; pin 0, ring 4x256 frames, 57 periods, 2026-12-25):
;;;;   reap-slot (begin):      median 100 ns, p99 300 ns
;;;;   write-stream (commit):  median 4,300 ns (steady-state; initial KSSTATE_RUN transition 73.2 ms)
;;;;   audio-position (poll):  median 3,500 ns, p99 30,500 ns
;;;;   avg device delay:       1632.8 frames (34.02 ms)

(in-package :isel)

(defhostisa audio-ks-raw
  :row ("XSPE_AUDIO_HOST" "ks_raw")
  :clock :monotonic
  :resources ((ring :slots 4))
  :sources ((period :kind :periodic)))

(defhostcmd audio-ks-raw reap-slot
  :reads (ring) :writes (ring)
  :kind :issue
  :cost (:cpu 100 :p99 300))

(defhostcmd audio-ks-raw write-stream
  :reads (ring) :writes (ring)
  :kind :issue
  :gives (irp-done :source period)
  :holds (ring :until irp-done)
  :cost (:cpu 4300 :p99 35000))

(defhostcmd audio-ks-raw audio-position
  :reads (ring)
  :kind :poll
  :takes irp-done
  :cost (:cpu 3500 :p99 30500))

(defhostcmd audio-ks-raw wait-overlapped
  :takes irp-done
  :kind :wait :on :period
  :cost (:cpu 2000 :p99 35000))
